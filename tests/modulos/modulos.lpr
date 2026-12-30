program modulos;

{$mode ObjFPC}{$H+}

// Modulos do migrador e a deteccao do RDW (MM1 e R1).
//   modulos --testes              casos sinteticos (pasta temporaria)
//   modulos --corpus <pasta>...   detecta pastas de projetos reais (so leitura)
//
// Compilar (da raiz do migrador):
//   fpc -B -MObjFPC -Sh -Fusrc/classes -FUlib/testes -FElib/testes tests/modulos/modulos.lpr

uses
  Classes, SysUtils, StrUtils,
  RALMig.Tipos, RALMig.Projeto, RALMig.Modulos, RALMig.Modulo.RDW,
  RALMig.Regras, RALMig.Inventario, RALMig.Motor, RALMig.Acoes.Projeto, RALMig.Acoes.Formulario, RALMig.Acoes.Codigo, RALMig.Modelos;

var
  GFalhas: integer = 0;

// Sem o FileUtil do LazUtils: os testes compilam so com o FPC.
procedure ListarFontes(const APasta: string; ALista: TStrings);
var
  vBusca: TSearchRec;
  vPasta, vExt: string;
begin
  vPasta := IncludeTrailingPathDelimiter(APasta);
  if FindFirst(vPasta + '*', faAnyFile, vBusca) <> 0 then
    Exit;
  try
    repeat
      if (vBusca.Name = '.') or (vBusca.Name = '..') then
        Continue;
      vExt := LowerCase(ExtractFileExt(vBusca.Name));
      if (vBusca.Attr and faDirectory) <> 0 then
        ListarFontes(vPasta + vBusca.Name, ALista)
      else if (vExt = '.pas') or (vExt = '.dpr') or (vExt = '.dfm') then
        ALista.Add(vPasta + vBusca.Name);
    until FindNext(vBusca) <> 0;
  finally
    FindClose(vBusca);
  end;
end;

procedure ApagarArvore(const APasta: string);
var
  vBusca: TSearchRec;
  vPasta: string;
begin
  vPasta := IncludeTrailingPathDelimiter(APasta);
  if FindFirst(vPasta + '*', faAnyFile, vBusca) = 0 then
  try
    repeat
      if (vBusca.Name = '.') or (vBusca.Name = '..') then
        Continue;
      if (vBusca.Attr and faDirectory) <> 0 then
        ApagarArvore(vPasta + vBusca.Name)
      else
        DeleteFile(vPasta + vBusca.Name);
    until FindNext(vBusca) <> 0;
  finally
    FindClose(vBusca);
  end;
  RemoveDir(vPasta);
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

procedure Gravar(const ACaminho, ATexto: string);
var
  vLista: TStringList;
begin
  ForceDirectories(ExtractFilePath(ACaminho));
  vLista := TStringList.Create;
  try
    vLista.Text := ATexto;
    vLista.SaveToFile(ACaminho);
  finally
    vLista.Free;
  end;
end;

function Detectar(const APasta: string; out AVersoes: string; out AMisto: boolean): TDeteccaoFramework;
var
  vLoc: TLocalizadorArquivos;
  vConj: TConjuntoArquivos;
  vMod: TModuloMigracao;
  vVers: TStringList;
begin
  vLoc := TLocalizadorArquivos.Create(APasta, False);
  try
    vLoc.Executar;
    vConj := vLoc.TomarConjunto;
  finally
    vLoc.Free;
  end;
  try
    vMod := BuscarModulo(ModuloRDW);
    Result := vMod.Detectar(vConj);
  finally
    vConj.Free;
  end;
  vVers := TStringList.Create;
  try
    Result.Versoes(vVers);
    vVers.Delimiter := ',';
    vVers.StrictDelimiter := True;
    AVersoes := vVers.DelimitedText;
  finally
    vVers.Free;
  end;
  AMisto := Result.Misto;
end;

procedure TestarNomes;
begin
  WriteLn('nomes');
  Conferir(VersaoDaUnit('uRESTDWBase') = OrigemRDW14, 'uRESTDWBase e da 1.4');
  Conferir(VersaoDaUnit('uDWJSONObject') = OrigemRDW14, 'uDWJSONObject e da 1.4');
  Conferir(VersaoDaUnit('uRESTDWBasic') = OrigemRDW21, 'uRESTDWBasic e da 2.1');
  Conferir(VersaoDaUnit('uRESTDWFCMTypes') = OrigemRDW21, 'uRESTDW* fora da lista 1.4 e da 2.1');
  Conferir(VersaoDaUnit('uRESTDWServerEvents') = '', 'uRESTDWServerEvents existe nas duas');
  Conferir(VersaoDaUnit('RALRESTDWCompat') = OrigemRESTDW2RAL, 'RALRESTDWCompat e do RESTDW2RAL');
  Conferir(VersaoDaUnit('Classes') = '', 'unit alheia nao e do RDW');
  Conferir(VersaoDaClasse('TRESTServicePooler') = OrigemRDW14, 'TRESTServicePooler 1.4');
  Conferir(VersaoDaClasse('TRESTDWIdServicePooler') = OrigemRDW21, 'TRESTDWIdServicePooler 2.1');
  Conferir(VersaoDaClasse('TRALRESTDWClient') = OrigemRESTDW2RAL, 'TRALRESTDW* e do RESTDW2RAL');
  Conferir(VersaoDaClasse('TForm1') = '', 'TForm1 nao e do RDW');
  Conferir(VersaoDoPacote('RestDatawareCORE') = OrigemRDW14, 'pacote RestDatawareCORE 1.4');
  Conferir(VersaoDoPacote('RESTDWCoreD12') = OrigemRDW21, 'RESTDWCoreD12: sufixo da IDE ignorado, 2.1');
  Conferir(VersaoDoPacote('RESTDWDriverFD') = OrigemRDW14, 'RESTDWDriverFD 1.4');
  Conferir(VersaoDoPacote('RESTDWFireDACDriver') = OrigemRDW21, 'RESTDWFireDACDriver 2.1');
  Conferir(VersaoDoPacote('RALRESTDWIndy') = OrigemRESTDW2RAL, 'RALRESTDWIndy do RESTDW2RAL');
  Conferir(VersaoDoPacote('rtl') = '', 'rtl nao e do RDW');
  Conferir(VersaoDoPacote('RAL') = '', 'RAL nao e do RDW');
end;

procedure TestarSintetico(const ARaiz: string);
const
  ProjetoComPacotes = '<Project><ItemGroup><DelphiCompile Include="app.dpr">' +
    '<MainSource>MainSource</MainSource></DelphiCompile></ItemGroup>' +
    '<PropertyGroup><DCC_UsePackage>rtl;vcl;RESTDWCore;RESTDWSocketIndy;IndyRAL;' +
    '$(DCC_UsePackage)</DCC_UsePackage></PropertyGroup></Project>';
var
  vDet: TDeteccaoFramework;
  vVers: string;
  vMisto: boolean;
begin
  WriteLn('projetos sinteticos');
  Gravar(ARaiz + 'a14' + PathDelim + 'app.dpr',
    'program app; uses Forms, uDWDatamodule in ''uDWDatamodule.pas'', Unit1 in ''Unit1.pas'' {Form1}; begin end.');
  Gravar(ARaiz + 'a14' + PathDelim + 'Unit1.pas',
    'unit Unit1; interface uses Classes, uRESTDWBase, uDWConsts; type TForm1 = class(TObject) end; implementation end.');
  Gravar(ARaiz + 'a14' + PathDelim + 'Unit1.dfm',
    'object Form1: TForm1' + LineEnding + '  object S: TRESTServicePooler' + LineEnding + '    ServicePort = 8082' + LineEnding +
    '  end' + LineEnding + 'end' + LineEnding);
  vDet := Detectar(ARaiz + 'a14', vVers, vMisto);
  try
    Conferir(vDet.Versao = OrigemRDW14, 'projeto 1.4: geracao rdw-1.4 (' + vDet.Versao + ')');
    Conferir(not vMisto, 'projeto 1.4 nao e misto');
    Conferir(vDet.Count >= 3, 'projeto 1.4: evidencia de unit e de classe');
  finally
    vDet.Free;
  end;

  Gravar(ARaiz + 'a21' + PathDelim + 'Unit2.pas',
    'unit Unit2; interface uses Classes, uRESTDWBasic, uRESTDWConsts, uRESTDWServerEvents; implementation end.');
  Gravar(ARaiz + 'a21' + PathDelim + 'Unit2.dfm',
    'object F: TForm' + LineEnding + '  object S: TRESTDWIdServicePooler' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  Gravar(ARaiz + 'a21' + PathDelim + 'app.dpr', 'program app; uses Unit2 in ''Unit2.pas''; begin end.');
  vDet := Detectar(ARaiz + 'a21', vVers, vMisto);
  try
    Conferir(vDet.Versao = OrigemRDW21, 'projeto 2.1: geracao rdw-2.1 (' + vDet.Versao + ')');
    Conferir(not vMisto, 'projeto 2.1 nao e misto (uRESTDWServerEvents e das duas)');
  finally
    vDet.Free;
  end;

  Gravar(ARaiz + 'mis' + PathDelim + 'U1.pas', 'unit U1; interface uses uRESTDWBase; implementation end.');
  Gravar(ARaiz + 'mis' + PathDelim + 'U2.pas', 'unit U2; interface uses uRESTDWBasic; implementation end.');
  Gravar(ARaiz + 'mis' + PathDelim + 'app.dpr', 'program app; uses U1 in ''U1.pas'', U2 in ''U2.pas''; begin end.');
  vDet := Detectar(ARaiz + 'mis', vVers, vMisto);
  try
    Conferir(vMisto, 'projeto misto e apontado como misto (' + vVers + ')');
  finally
    vDet.Free;
  end;

  Gravar(ARaiz + 'r2r' + PathDelim + 'U3.pas', 'unit U3; interface uses RALRESTDWCompat; implementation end.');
  Gravar(ARaiz + 'r2r' + PathDelim + 'app.dpr', 'program app; uses U3 in ''U3.pas''; begin end.');
  vDet := Detectar(ARaiz + 'r2r', vVers, vMisto);
  try
    Conferir(vDet.Versao = OrigemRESTDW2RAL, 'projeto do conversor: restdw2ral (' + vDet.Versao + ')');
  finally
    vDet.Free;
  end;

  Gravar(ARaiz + 'nada' + PathDelim + 'U4.pas', 'unit U4; interface uses SysUtils, Classes; implementation end.');
  Gravar(ARaiz + 'nada' + PathDelim + 'app.dpr', 'program app; uses U4 in ''U4.pas''; begin end.');
  vDet := Detectar(ARaiz + 'nada', vVers, vMisto);
  try
    Conferir(vDet.Count = 0, 'projeto sem RDW: nenhuma evidencia');
  finally
    vDet.Free;
  end;

  Gravar(ARaiz + 'pk' + PathDelim + 'app.dpk',
    'package app; requires rtl, RESTDWCore, RESTDWIndySockets; contains U5 in ''U5.pas''; end.');
  Gravar(ARaiz + 'pk' + PathDelim + 'U5.pas', 'unit U5; interface implementation end.');
  vDet := Detectar(ARaiz + 'pk', vVers, vMisto);
  try
    Conferir(vDet.Versao = OrigemRDW21, 'pacote requires RESTDWCore: 2.1 (' + vDet.Versao + ')');
  finally
    vDet.Free;
  end;

  // o DCC_UsePackage traz os pacotes instalados na IDE, usados ou nao
  Gravar(ARaiz + 'ide' + PathDelim + 'app.dproj', ProjetoComPacotes);
  Gravar(ARaiz + 'ide' + PathDelim + 'app.dpr',
    'program app; uses RALServer, U6 in ''U6.pas''; begin end.');
  Gravar(ARaiz + 'ide' + PathDelim + 'U6.pas',
    'unit U6; interface uses RALIndyServer; implementation end.');
  vDet := Detectar(ARaiz + 'ide', vVers, vMisto);
  try
    Conferir((vDet.Count = 0) and (vDet.Versao = ''),
      'RDW so instalado na IDE (DCC_UsePackage): projeto nao e do RDW (' + vDet.Versao + ')');
  finally
    vDet.Free;
  end;

  // com 1.4 no codigo, os pacotes 2.1 da IDE nao mudam a geracao
  Gravar(ARaiz + 'ide14' + PathDelim + 'app.dproj', ProjetoComPacotes);
  Gravar(ARaiz + 'ide14' + PathDelim + 'app.dpr',
    'program app; uses uRESTDWBase; begin end.');
  vDet := Detectar(ARaiz + 'ide14', vVers, vMisto);
  try
    Conferir((vDet.Versao = OrigemRDW14) and not vMisto,
      'codigo 1.4 com pacotes 2.1 na IDE: 1.4 (' + vVers + ')');
  finally
    vDet.Free;
  end;

  // o codigo so tem unit das duas geracoes: ai os pacotes desempatam
  Gravar(ARaiz + 'idegen' + PathDelim + 'app.dproj', ProjetoComPacotes);
  Gravar(ARaiz + 'idegen' + PathDelim + 'app.dpr',
    'program app; uses uRESTDWServerEvents; begin end.');
  vDet := Detectar(ARaiz + 'idegen', vVers, vMisto);
  try
    Conferir(vDet.Versao = OrigemRDW21,
      'unit das duas geracoes: os pacotes da IDE desempatam (' + vDet.Versao + ')');
  finally
    vDet.Free;
  end;
end;

function LerTudo(const ACaminho: string): string;
var
  vLista: TStringList;
begin
  vLista := TStringList.Create;
  try
    vLista.LoadFromFile(ACaminho);
    Result := vLista.Text;
  finally
    vLista.Free;
  end;
end;

procedure TestarRemocao(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
  vLista: TList;
  vErro: boolean;
  vInt: integer;
begin
  WriteLn('rdw 1.4 -> RAL 2.0: units e pacotes saem (R2)');
  vPasta := ARaiz + 'r2' + PathDelim;
  Gravar(vPasta + 'app.dpr',
    'program app;' + LineEnding + 'uses' + LineEnding + '  Forms,' + LineEnding +
    '  uDWDatamodule in ''uDWDatamodule.pas'',' + LineEnding +
    '  Unit1 in ''Unit1.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding +
    '  Classes, uRESTDWBase, SysUtils, uDWConsts;' + LineEnding + '{$DEFINE RDWSYNOPSE}' + LineEnding + '{$DEFINE MEUDEFINE}' + LineEnding +
    'implementation' + LineEnding + 'end.');
  Gravar(vPasta + 'app.dproj',
    '<Project>' + LineEnding + '  <PropertyGroup>' + LineEnding +
    '    <DCC_UsePackage>vcl;RestDatawareCORE;RESTDWDriverFD;rtl;$(DCC_UsePackage)</DCC_UsePackage>' + LineEnding +
    '    <DCC_UnitSearchPath>..\src;$(RDW)\CORE\Source;C:\libs\REST DataWare\Source;$(DCC_UnitSearchPath)</DCC_UnitSearchPath>' + LineEnding +
    '    <DCC_Define>DEBUG;RDWSYNOPSE;$(DCC_Define)</DCC_Define>' + LineEnding +
    '  </PropertyGroup>' + LineEnding + '</Project>');
  Gravar(vPasta + 'app.lpi',
    '<?xml version="1.0"?>' + LineEnding + '<CONFIG>' + LineEnding + '  <ProjectOptions>' + LineEnding +
    '    <RequiredPackages Count="2">' + LineEnding +
    '      <Item1>' + LineEnding + '        <PackageName Value="LCL"/>' + LineEnding + '      </Item1>' + LineEnding +
    '      <Item2>' + LineEnding + '        <PackageName Value="resteasyobjectscore"/>' + LineEnding + '      </Item2>' + LineEnding +
    '    </RequiredPackages>' + LineEnding + '  </ProjectOptions>' + LineEnding + '</CONFIG>');
  Gravar(vPasta + 'Unit1.dfm',
    'object Form1: TForm1' + LineEnding + '  object Servidor: TRESTServicePooler' + LineEnding +
    '    ServicePort = 8082' + LineEnding + '    RootPath = ''/api''' + LineEnding +
    '    CORS = True' + LineEnding + '    CORS_CustomHeaders.Strings = (''X-A: 1'')' + LineEnding + '  end' + LineEnding +
    '  object Lote: TRESTDWBatchMove' + LineEnding + '  end' + LineEnding +
    '  object Cliente: TRESTClientPooler' + LineEnding + '    Host = ''localhost''' + LineEnding + '    Port = 8082' + LineEnding +
    '    RequestTimeOut = 10000' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  vLista := TList.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '1.4';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    vErro := False;
    for vInt := 0 to vMotor.Resultado.Erros.Count - 1 do
    begin
      WriteLn('        erro: ', vMotor.Resultado.Erros[vInt]);
      vErro := True;
    end;
    Conferir(not vErro, 'a cadeia rdw 1.4 -> 2.0 monta e simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'Unit1.pas');
    Conferir((Pos('uRESTDWBase', vTexto) = 0) and (Pos('uDWConsts', vTexto) = 0),
      'Unit1.pas: units do RDW fora do uses');
    Conferir((Pos('RDWSYNOPSE', vTexto) = 0) and (Pos('MEUDEFINE', vTexto) > 0),
      'Unit1.pas: {$DEFINE} do RDW sai, o do usuario fica');
    Conferir((Pos('Classes', vTexto) > 0) and (Pos('SysUtils', vTexto) > 0),
      'Unit1.pas: units alheias ficam');
    vTexto := LerTudo(vPasta + 'Unit1.dfm');
    Conferir(Pos('Servidor: TRALIndyServer', vTexto) > 0, 'Unit1.dfm: o servidor virou TRALIndyServer');
    // RootPath is the folder of files RDW serves, not a prefix of the URL
    Conferir((Pos('Port = 8082', vTexto) > 0) and (Pos('PathBase', vTexto) = 0) and (Pos('RootPath', vTexto) = 0) and
             (Pos('ServicePort', vTexto) = 0), 'Unit1.dfm: ServicePort renomeado, RootPath fora');
    Conferir(Pos('TRALCORSPlugin', vTexto) > 0, 'Unit1.dfm: CORS = True virou TRALCORSPlugin');
    Conferir(Pos('Options.AllowOrigin = ''*''', vTexto) > 0, 'Unit1.dfm: AllowOrigin = ''*''');
    Conferir(Pos('CORS_CustomHeaders', vTexto) = 0, 'Unit1.dfm: CORS_CustomHeaders saiu (item manual)');
    Conferir(vMotor.Resultado.ManualCount > 0, 'o CORS virou item manual');
    Conferir(Pos('Lote: TRESTDWBatchMove', vTexto) = 0, 'o BatchMove (sem equivalente) sai do formulario, com item manual');
    Conferir((Pos('Cliente: TRALClient', vTexto) > 0) and (Pos('RequestTimeout = 10000', vTexto) > 0) and
             (Pos('Host', vTexto) = 0) and ((Pos('BaseURL.Strings = (', vTexto) > 0) and (Pos('''http://localhost:8082''', vTexto) > 0)), 'Unit1.dfm: o cliente virou TRALClient com BaseURL');
    vTexto := LerTudo(vPasta + 'Unit1.pas');
    Conferir(Pos('RALClient', vTexto) > 0, 'Unit1.pas: RALClient entrou no uses');
    Conferir(Pos('RALIndyServer', vTexto) > 0, 'Unit1.pas: RALIndyServer entrou no uses');
    vTexto := LerTudo(vPasta + 'app.dpr');
    Conferir(Pos('uDWDatamodule', vTexto) = 0, 'app.dpr: unit do RDW fora do uses');
    Conferir(Pos('Unit1', vTexto) > 0, 'app.dpr: Unit1 fica');
    vTexto := LerTudo(vPasta + 'app.dproj');
    Conferir((Pos('RestDatawareCORE', vTexto) = 0) and (Pos('RESTDWDriverFD', vTexto) = 0),
      'app.dproj: pacotes do RDW fora');
    Conferir((Pos('$(RDW)', vTexto) = 0) and (Pos('REST DataWare', vTexto) = 0),
      'app.dproj: caminhos do RDW fora');
    Conferir((Pos('..\src;', vTexto) > 0) and (Pos('$(DCC_UnitSearchPath)', vTexto) > 0),
      'app.dproj: caminhos alheios e a macro ficam');
    Conferir((Pos('RDWSYNOPSE', vTexto) = 0) and (Pos('DEBUG;', vTexto) > 0),
      'app.dproj: define do RDW fora, os outros ficam');
    Conferir((Pos('vcl;', vTexto) > 0) and (Pos('rtl', vTexto) > 0) and (Pos('$(DCC_UsePackage)', vTexto) > 0),
      'app.dproj: pacotes alheios e a macro ficam');
    vTexto := LerTudo(vPasta + 'app.lpi');
    Conferir(Pos('resteasyobjectscore', vTexto) = 0, 'app.lpi: pacote do RDW fora');
    Conferir(Pos('LCL', vTexto) > 0, 'app.lpi: LCL fica');
    Conferir((Pos('Count="3"', vTexto) > 0) and (Pos('Item4', vTexto) = 0) and (Pos('pascalral', vTexto) > 0) and (Pos('indyral', vTexto) > 0),
      'app.lpi: o nucleo e o motor do RAL entram no lugar do pacote do RDW e o Count acompanha');
  finally
    vLista.Free;
    vMotor.Free;
  end;
  // idempotencia
  vMotor := TMotorMigracao.Create;
  vLista := TList.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '1.4';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    vMotor.Conjunto.ListarAlterados(vLista);
    Conferir(vLista.Count = 0, 'a segunda rodada nao muda arquivo nenhum');
  finally
    vLista.Free;
    vMotor.Free;
  end;
end;

procedure TestarPlugins21(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
begin
  WriteLn('rdw 2.1 -> RAL 2.0: motores e plugins do servidor');
  vPasta := ARaiz + 'p21' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + LineEnding + 'uses Forms, Unit1 in ''Unit1.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding +
    '  Classes, uRESTDWBasic, uRESTDWAuthenticators;' + LineEnding + 'implementation' + LineEnding + 'end.');
  Gravar(vPasta + 'Unit1.dfm',
    'object Form1: TForm1' + LineEnding + '  object Fp: TRESTDWfpHttpServicePooler' + LineEnding +
    '    ServicePort = 9000' + LineEnding + '  end' + LineEnding +
    '  object Ics: TRESTDWIcsServicePooler' + LineEnding + '    ServicePort = 9001' + LineEnding + '  end' + LineEnding +
    '  object Auth: TRESTDWAuthBasic' + LineEnding + '    UserName = ''u''' + LineEnding + '    Password = ''p''' + LineEnding + '  end' + LineEnding +
    '  object Tok: TRESTDWAuthToken' + LineEnding + '    LifeCycle = 600' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '2.1';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    Conferir(vMotor.Resultado.Erros.Count = 0, 'a cadeia rdw 2.1 -> 2.0 simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'Unit1.dfm');
    Conferir(Pos('Fp: TRALfpHttpServer', vTexto) > 0, 'fpHttp virou TRALfpHttpServer');
    Conferir(Pos('Ics: TRALIndyServer', vTexto) > 0, 'ICS virou TRALIndyServer');
    Conferir(Pos('Auth: TRALServerBasicAuth', vTexto) > 0, 'AuthBasic virou TRALServerBasicAuth');
    Conferir(Pos('Tok: TRALServerJWTAuth', vTexto) > 0, 'AuthToken virou TRALServerJWTAuth');
    Conferir(Pos('ExpirationSecs = 600', vTexto) > 0, 'LifeCycle virou ExpirationSecs');
    vTexto := LerTudo(vPasta + 'Unit1.pas');
    Conferir((Pos('uRESTDWAuthenticators', vTexto) = 0) and (Pos('RALAuthentication', vTexto) > 0), 'uses: RDW sai, RALAuthentication entra');
  finally
    vMotor.Free;
  end;
end;

procedure TestarHandlers(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
begin
  WriteLn('rdw: corpo dos handlers (R4)');
  vPasta := ARaiz + 'h14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + LineEnding + 'uses Forms, uDM in ''uDM.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'uDM.pas',
    'unit uDM;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding +
    '  Classes, uRESTDWBase, uDWAbout;' + LineEnding +
    'type' + LineEnding + '  TDM = class(TDataModule)' + LineEnding +
    '    procedure OlaReplyEvent(var Params: TRESTDWParams; var Result: string);' + LineEnding +
    '    procedure ListaReplyEvent(var Params: TRESTDWParams; const Result: TStringList);' + LineEnding +
    '    procedure OutroReplyEvent(const Params: TRESTDWParams; var ContentType, Result: string; const RequestType: TRequestType; var StatusCode: Integer);' + LineEnding +
    '  end;' + LineEnding + 'implementation' + LineEnding +
    'procedure TDM.OlaReplyEvent(var Params: TRESTDWParams; var Result: string);' + LineEnding +
    'begin' + LineEnding +
    '  Result := ''{"ola":"'' + Params.ItemsString[''nome''].AsString + ''"}'';' + LineEnding +
    '  if Params.ItemsString[''n''].AsFloat > 1 then Result := ''x'';' + LineEnding + 'end;' + LineEnding +
    'procedure TDM.ListaReplyEvent(var Params: TRESTDWParams; const Result: TStringList);' + LineEnding +
    'begin' + LineEnding +
    '  Result.Text := Params.ItemsString[''a''].Value;' + LineEnding +
    '  Result.Add(''b'');' + LineEnding + 'end;' + LineEnding +
    'procedure TDM.OutroReplyEvent(const Params: TRESTDWParams; var ContentType, Result: string; const RequestType: TRequestType; var StatusCode: Integer);' + LineEnding +
    'begin' + LineEnding +
    '  ContentType := ''text/plain'';' + LineEnding + '  StatusCode := 201;' + LineEnding +
    '  if RequestType = rtGet then Result := ''g'';' + LineEnding + '  Params.Foo;' + LineEnding + 'end;' + LineEnding + 'end.');
  Gravar(vPasta + 'uDM.dfm',
      'object DM: TDM' + LineEnding + '  object Eventos: TDWServerEvents' + LineEnding +
      '    IgnoreInvalidParams = False' + LineEnding + '    Events = <' + LineEnding +
      '      item' + LineEnding + '        DWParams = <' + LineEnding + '          item' + LineEnding +
      '            ParamName = ''x''' + LineEnding + '          end>' + LineEnding +
      '        JsonMode = jmDataware' + LineEnding + '        Name = ''ola''' + LineEnding +
      '        EventName = ''ola''' + LineEnding + '        OnReplyEvent = OlaReplyEvent' + LineEnding + '      end' + LineEnding +
      '      item' + LineEnding + '        Name = ''lista''' + LineEnding + '        EventName = ''lista''' + LineEnding +
      '        OnReplyEvent = ListaReplyEvent' + LineEnding + '        Routes.All.NeedAuthorization = False' + LineEnding + '      end>' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '1.4';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    if vMotor.Resultado.Erros.Count > 0 then
      WriteLn('        erro: ', vMotor.Resultado.Erros[0]);
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'uDM.pas');
    Conferir(Pos('procedure OlaReplyEvent(ARequest: TRALRequest; AResponse: TRALResponse);', vTexto) > 0, 'declaracao reescrita');
    Conferir(Pos('procedure TDM.OlaReplyEvent(ARequest: TRALRequest; AResponse: TRALResponse);', vTexto) > 0, 'implementacao reescrita');
    Conferir(Pos('AResponse.ResponseText := ''{"ola":"'' + ARequest.Params.Get[''nome''].AsString', vTexto) > 0, 'Result := e ItemsString viram ResponseText e Params.Get');
    Conferir(Pos('ARequest.Params.Get[''n''].AsDouble > 1', vTexto) > 0, 'AsFloat vira AsDouble');
    Conferir(Pos('RDWAddLine(AResponse, ''b'');', vTexto) > 0, 'Result.Add vira RDWAddLine');
    // Outro (Params.Foo) has no equivalent: the original is kept under RALMIG_RDW and a stub with the new signature stays
    Conferir(Pos('{$IFDEF RALMIG_RDW}', vTexto) > 0, 'o handler sem equivalente fica guardado sob o IFDEF');
    Conferir(Pos('procedure TDM.OutroReplyEvent(ARequest: TRALRequest; AResponse: TRALResponse);' + #10 + 'begin', vTexto) > 0, 'o handler Outro virou um esqueleto com a assinatura nova');
    Conferir(Pos('RALRequest', vTexto) > 0, 'RALRequest no uses');
    Conferir(Pos('uRESTDWBase', vTexto) = 0, 'uses do RDW fora');
    vTexto := LerTudo(vPasta + 'uDM.dfm');
    Conferir(Pos('Eventos', vTexto) = 0, 'o objeto ServerEvents saiu do formulario');
    vTexto := LerTudo(vPasta + 'uDM.pas');
    Conferir(Pos('class procedure CriarRotasEventos(AServidor: TRALServer; const APrefixos: string = ''/'');', vTexto) > 0, 'declaracao de CriarRotasEventos');
    Conferir(Pos('AddEvent(''ola'', ''OlaReplyEvent'', [''x''])', vTexto) > 0, 'rota ola criada com o handler e o parametro declarado');
    Conferir(Pos('AddEvent(''lista'', ''ListaReplyEvent'', [], [amALL], [], [amALL])', vTexto) > 0, 'rota lista (publica no original) sem autenticacao');
    Conferir(Pos('class procedure LigarAoServidor(', vTexto) > 0, 'declaracao de LigarAoServidor');
    Conferir(FileExists(vPasta + 'RALMigRDW.pas') and (Pos('RALMigRDW in', LerTudo(vPasta + 'app.dpr')) > 0), 'a unit das rotas entra na pasta e no dpr');
    Conferir(Pos('RALTypes', vTexto) > 0, 'RALTypes no uses por causa do amALL');
    Conferir(Pos('RALServer', vTexto) > 0, 'RALServer no uses');
    Conferir(vMotor.Resultado.ManualCount >= 1, 'o handler sem equivalente vira item manual');
  finally
    vMotor.Free;
  end;
end;

procedure TestarServidorCodigo(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
begin
  WriteLn('rdw: ServicePort e RootPath do servidor no codigo');
  vPasta := ARaiz + 'sc14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + LineEnding + 'uses Forms, uF in ''uF.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'uF.pas',
    'unit uF;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding + '  Classes, uRESTDWBase;' + LineEnding +
    'type' + LineEnding + '  TF = class(TForm)' + LineEnding + '    Srv: TRESTServicePooler;' + LineEnding +
    '    procedure Liga;' + LineEnding + '  end;' + LineEnding + 'implementation' + LineEnding +
    'procedure TF.Liga;' + LineEnding + 'begin' + LineEnding + '  Srv.ServicePort := 8082;' + LineEnding +
    '  Srv.RootPath := ''/api'';' + LineEnding + 'end;' + LineEnding + 'end.');
  Gravar(vPasta + 'uF.dfm', 'object F: TF' + LineEnding + '  object Srv: TRESTServicePooler' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '1.4';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'uF.pas');
    Conferir(Pos('Srv.Port := 8082;', vTexto) > 0, 'ServicePort vira Port no codigo');
    Conferir(Pos('RDWFiles(Srv).RootPath := ''/api'';', vTexto) > 0, 'RootPath vai para RALMigRDWFiles');
  finally
    vMotor.Free;
  end;
end;

{ A server and a client written as the working examples are: what matters is that the
  migrated project does the same when it runs, so each piece is checked by itself }
procedure TestarExecucao(const ARaiz: string);
const
  E = LineEnding;
var
  vMotor: TMotorMigracao;
  vInt: integer;
  vPasta, vTexto: string;
begin
  WriteLn('rdw: servidor ligado pela classe, autenticacao, arquivos, certificado e TJSONValue');
  vPasta := ARaiz + 'ex14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + E + 'uses' + E + '  Forms,' + E + '  uF in ''uF.pas'' {F},' + E +
    '  uDM in ''uDM.pas'' {dm: TDataModule},' + E + '  uCli in ''uCli.pas'' {Cli};' + E + 'begin' + E + 'end.');
  Gravar(vPasta + 'uF.pas', 'unit uF;' + E + 'interface' + E + 'uses' + E + '  Classes, Forms, uDWAbout, uRESTDWBase;' + E +
    'type' + E + '  TF = class(TForm)' + E + '    Srv: TRESTServicePooler;' + E + '    procedure Liga;' + E + '  end;' + E +
    'var' + E + '  F: TF;' + E + 'implementation' + E + 'uses uDM;' + E + '{$R *.dfm}' + E +
    'procedure TF.Liga;' + E + 'begin' + E +
    '  Srv.ServerMethodClass := TDM;' + E +
    '  Srv.ServerParams.UserName := ''u'';' + E +
    '  Srv.AuthenticationOptions.AuthorizationOption := rdwAONone;' + E +
    '  Srv.RootPath := ExtractFilePath(ParamStr(0));' + E +
    '  Srv.SSLCertFile := ''c.pem'';' + E +
    '  Srv.Active := True;' + E + 'end;' + E + 'end.');
  Gravar(vPasta + 'uF.dfm', 'object F: TF' + E + '  object Srv: TRESTServicePooler' + E + '    CORS = True' + E +
    '    ServicePort = 8082' + E +
    '    ServerParams.HasAuthentication = True' + E + '    ServerParams.UserName = ''admin''' + E +
    '    ServerParams.Password = ''admin''' + E + '    ServerContext = ''ctx''' + E + '    RootPath = ''/''' + E + '  end' + E + 'end' + E);
  Gravar(vPasta + 'uDM.pas', 'unit uDM;' + E + 'interface' + E + 'uses' + E +
    '  System.SysUtils, System.Classes, uDWDataModule, uRESTDWServerEvents, uDWJSONObject, System.JSON;' + E +
    'type' + E + '  TDM = class(TServerMethodDataModule)' + E + '    Ev: TDWServerEvents;' + E +
    '    procedure EvArqReplyEvent(var Params: TDWParams; var Result: string);' + E + '  end;' + E +
    'var' + E + '  dm: TDM;' + E + 'implementation' + E + '{$R *.dfm}' + E +
    'procedure TDM.EvArqReplyEvent(var Params: TDWParams; var Result: string);' + E + 'var' + E +
    '  body: TJSONValue;' + E + '  ret: uDWJsonObject.TJSONValue;' + E + '  s: TMemoryStream;' + E + 'begin' + E +
    '  body := TJSONObject.ParseJSONValue(Params.ItemsString[''UNDEFINED''].AsString) as TJSONValue;' + E +
    '  s := TMemoryStream.Create;' + E + '  ret := uDWJsonObject.TJSONValue.Create;' + E +
    '  ret.LoadFromStream(s);' + E + '  Result := ret.ToJSON;' + E + '  ret.DisposeOf;' + E +
    '  dm.Tag := 1;' + E + 'end;' + E + 'end.');
  Gravar(vPasta + 'uDM.dfm', 'object DM: TDM' + E + '  Encoding = esUtf8' + E + '  object Ev: TDWServerEvents' + E + '    Events = <' + E +
    '      item' + E + '        JsonMode = jmPureJSON' + E + '        Name = ''arq''' + E + '        EventName = ''arq''' + E +
    '        OnReplyEvent = EvArqReplyEvent' + E + '      end>' + E + '  end' + E + 'end' + E);
  Gravar(vPasta + 'uCli.pas', 'unit uCli;' + E + 'interface' + E + 'uses' + E + '  Classes, Forms, REST.Client, uDWJSONObject;' + E +
    'type' + E + '  TCli = class(TForm)' + E + '    RESTClient: TRESTClient;' + E + '    procedure Vai;' + E + '  end;' + E +
    'implementation' + E + '{$R *.dfm}' + E + 'procedure TCli.Vai;' + E + 'begin' + E +
    '  RESTClient.BaseURL := ''http://x'';' + E + 'end;' + E + 'end.');
  Gravar(vPasta + 'uCli.dfm', 'object Cli: TCli' + E + '  object RESTClient: TRESTClient' + E + '    BaseURL = ''http://h''' + E + '  end' + E + 'end' + E);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '1.4';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    for vInt := 0 to vMotor.Resultado.ManualCount - 1 do
      WriteLn('        manual: ', vMotor.Resultado.Manuais[vInt].Regra, ' ', vMotor.Resultado.Manuais[vInt].Problema);
    Conferir(vMotor.Resultado.ManualCount = 0, 'nada fica para fazer a mao');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'uF.pas');
    Conferir(Pos('TDM.LigarAoServidor(Srv, ''/,/ctx'');', vTexto) > 0, 'ServerMethodClass vira LigarAoServidor com o contexto');
    Conferir(Pos('RDWAuth(Srv).UserName := ''u'';', vTexto) > 0, 'ServerParams no codigo vai para RDWAuth');
    Conferir(Pos('RDWAuth(Srv).AuthorizationOption := rdwAONone;', vTexto) > 0, 'AuthenticationOptions no codigo vai para RDWAuth');
    Conferir(Pos('RDWFiles(Srv).RootPath := ExtractFilePath(ParamStr(0));', vTexto) > 0, 'RootPath no codigo vai para RDWFiles');
    Conferir(Pos('RDWTLS(Srv).SSLCertFile := ''c.pem'';', vTexto) > 0, 'o certificado no codigo vai para RDWTLS');
    Conferir((Pos(': TRALServerBasicAuth;', vTexto) > 0) and (Pos(': TRALCORSPlugin;', vTexto) > 0), 'os plugins criados no formulario tem campo na classe');
    Conferir((Pos('RALAuthentication', vTexto) > 0) and (Pos('RALCORS', vTexto) > 0), 'e a unit deles no uses');
    Conferir((Pos('RALMigRDWAuth', vTexto) > 0) and (Pos('RALMigRDWFiles', vTexto) > 0) and (Pos('RALMigRDWTLS', vTexto) > 0), 'units de apoio no uses');
    Conferir(Pos('RALMIG_RDW', vTexto) = 0, 'nenhum metodo do servidor foi desativado');
    vTexto := LerTudo(vPasta + 'uF.dfm');
    Conferir((Pos('UserName = ''admin''', vTexto) > 0) and (Pos('ServerParams', vTexto) = 0) and (Pos('ServerContext', vTexto) = 0), 'ServerParams do formulario vira TRALServerBasicAuth');
    vTexto := LerTudo(vPasta + 'uDM.pas');
    Conferir(Pos('ParseJSONValue(ARequest.RequestText)', vTexto) > 0, 'UNDEFINED vira o corpo da requisicao');
    Conferir(Pos('body: TJSONValue;', vTexto) > 0, 'o TJSONValue do Delphi continua');
    Conferir((Pos('ret: TRALMigRDWValue;', vTexto) > 0) and (Pos('ret := TRALMigRDWValue.Create;', vTexto) > 0), 'o TJSONValue do RDW vira TRALMigRDWValue');
    Conferir(Pos('RALMIG_RDW', vTexto) = 0, 'o handler continua ativo');
    vTexto := LerTudo(vPasta + 'uCli.pas');
    Conferir((Pos('RESTClient: TRESTClient;', vTexto) > 0) and (Pos('RALMIG_RDW', vTexto) = 0) and (Pos('uDWJSONObject', vTexto) = 0), 'o TRESTClient do Delphi nao e do RDW');
    Conferir(vMotor.Resultado.ComportamentoCount > 0, 'avisa do DataModule global');
    Conferir((LerTudo(vPasta + 'RALMigRDWAuth.pas') = ModeloDeUnit('RALMigRDWAuth')) and
             (LerTudo(vPasta + 'RALMigRDW.pas') = ModeloDeUnit('RALMigRDW')) and
             (LerTudo(vPasta + 'RALMigRDWJSON.pas') = ModeloDeUnit('RALMigRDWJSON')), 'as units de apoio saem inteiras: nenhuma regra mexe nelas');
    vTexto := LerTudo(vPasta + 'uF.pas') + LerTudo(vPasta + 'uDM.pas') + LerTudo(vPasta + 'app.dpr');
    vMotor.Simular;
    Conferir(vMotor.Resultado.ManualCount = 0, 'rodar de novo nao acha nada a fazer');
    vMotor.Gravar(False);
    Conferir((LerTudo(vPasta + 'uF.pas') + LerTudo(vPasta + 'uDM.pas') + LerTudo(vPasta + 'app.dpr') = vTexto) and
             (LerTudo(vPasta + 'RALMigRDWAuth.pas') = ModeloDeUnit('RALMigRDWAuth')), 'e nao muda nada');
  finally
    vMotor.Free;
  end;
end;

procedure TestarRestUrl(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
begin
  WriteLn('rdw: chamadas do cliente REST com URL completa');
  vPasta := ARaiz + 'ru21' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + LineEnding + 'uses Forms, uF in ''uF.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'uF.pas',
    'unit uF;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding + '  Classes, uRESTDWIdBase;' + LineEnding +
    'type' + LineEnding + '  TF = class(TDataModule)' + LineEnding + '    Cli: TRESTDWIdClientREST;' + LineEnding +
    '    procedure Liga;' + LineEnding + '  end;' + LineEnding + 'implementation' + LineEnding +
    'procedure TF.Liga;' + LineEnding + 'var' + LineEnding + '  vTxt: string;' + LineEnding + '  vHdr: TStringList;' + LineEnding +
    '  vBody, vResp: TMemoryStream;' + LineEnding + 'begin' + LineEnding +
    '  vTxt := Cli.Get(''http://h:1/x'', nil, False);' + LineEnding +
    '  Cli.Get(''http://h:1/y'', vHdr, vResp, True);' + LineEnding +
    '  Cli.Put(''http://h:1/z'', nil, vBody, vResp, False);' + LineEnding +
    '  Cli.Post(''http://h:1/w'', nil, vBody, False, False);' + LineEnding +
    '  Cli.Post(''http://h:1/v'', nil, vHdr, nil);' + LineEnding +
    'end;' + LineEnding + 'end.');
  Gravar(vPasta + 'uF.dfm', 'object F: TF' + LineEnding + '  object Cli: TRESTDWIdClientREST' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '2.1';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'uF.pas');
    Conferir(Pos('vTxt := RALMigRestGetText(Cli, ''http://h:1/x'', nil);', vTexto) > 0, 'Get com texto');
    Conferir(Pos('RALMigRestGet(Cli, ''http://h:1/y'', vHdr, vResp);', vTexto) > 0, 'Get com stream, sem o Boolean');
    Conferir(Pos('RALMigRestPut(Cli, ''http://h:1/z'', nil, vBody, vResp);', vTexto) > 0, 'Put com corpo');
    Conferir(Pos('RALMigRestPost(Cli, ''http://h:1/w'', nil, vBody, nil);', vTexto) > 0, 'Post com corpo');
    Conferir(Pos('Cli.Post(''http://h:1/v'', nil, vHdr, nil)', vTexto) > 0, 'Post com lista de strings continua como estava (para o item manual)');
    Conferir(Pos('RALMigRest', LerTudo(vPasta + 'app.dpr')) > 0, 'a unit entra no dpr');
    Conferir(FileExists(vPasta + 'RALMigRest.pas'), 'a unit foi escrita ao lado do projeto');
    Conferir(Pos('function RALMigRestGetText', LerTudo(vPasta + 'RALMigRest.pas')) > 0, 'e traz as funcoes');
  finally
    vMotor.Free;
  end;
end;

procedure TestarBanco(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
begin
  WriteLn('rdw: banco em 3 camadas (R5)');
  vPasta := ARaiz + 'db14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + LineEnding + 'uses Forms, Unit1 in ''Unit1.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding +
    '  Classes, uRESTDWPoolerDB;' + LineEnding +
    'type' + LineEnding + '  TForm1 = class(TForm)' + LineEnding + '    Banco: TRESTDWDataBase;' + LineEnding +
    '    procedure Liga;' + LineEnding + '    procedure LigaOuDesliga;' + LineEnding + '    procedure LeFora;' + LineEnding + '    procedure Login;' + LineEnding + '  end;' + LineEnding +
    'implementation' + LineEnding +
    'procedure TForm1.Liga;' + LineEnding + 'begin' + LineEnding + '  if not Banco.Active then' + LineEnding + '  begin' + LineEnding +
    '    Banco.PoolerService := ''h'';' + LineEnding + '    Banco.PoolerPort := 80;' + LineEnding + '  end;' + LineEnding + 'end;' + LineEnding +
    'procedure TForm1.LigaOuDesliga;' + LineEnding + 'begin' + LineEnding + '  if not Banco.Active then' + LineEnding + '  begin' + LineEnding +
    '    Banco.PoolerService := ''h'';' + LineEnding + '    Banco.PoolerPort := 80;' + LineEnding + '  end' + LineEnding + '  else' + LineEnding + '    Banco.Close;' + LineEnding + 'end;' + LineEnding +
    'procedure TForm1.LeFora;' + LineEnding + 'begin' + LineEnding + '  if not Banco.Active then' + LineEnding + '  begin' + LineEnding +
    '    Banco.PoolerService := ''h'';' + LineEnding + '    Banco.PoolerPort := 80;' + LineEnding + '  end;' + LineEnding + '  if Banco.Active then' + LineEnding + '    Banco.Close;' + LineEnding + 'end;' + LineEnding +
    'procedure TForm1.Login;' + LineEnding + 'begin' + LineEnding +
    '  case Idx of' + LineEnding + '    0: Banco.AuthenticationOptions.AuthorizationOption := rdwAONone;' + LineEnding +
    '    1: Banco.AuthenticationOptions.AuthorizationOption := rdwAOBasic;' + LineEnding +
    '    2: Banco.AuthenticationOptions.AuthorizationOption := rdwAOBearer;' + LineEnding + '  end;' + LineEnding +
    '  if Banco.AuthenticationOptions.AuthorizationOption in [rdwAOBearer, rdwAOToken] then' + LineEnding + '  begin' + LineEnding +
    '    TRDWAuthOptionBearerClient(Banco.AuthenticationOptions.OptionParams).Token := Edit1.Text;' + LineEnding + '  end' + LineEnding +
    '  else if Banco.AuthenticationOptions.AuthorizationOption = rdwAOBasic then' + LineEnding + '  begin' + LineEnding +
    '    TRDWAuthOptionBasic(Banco.AuthenticationOptions.OptionParams).Username := Edit1.Text;' + LineEnding + '  end;' + LineEnding + 'end;' + LineEnding +
    'end.');
  Gravar(vPasta + 'Unit1.dfm',
    'object Form1: TForm1' + LineEnding + '  object Banco: TRESTDWDataBase' + LineEnding + '    PoolerService = ''srv''' + LineEnding + '    PoolerPort = 8082' + LineEnding + '  end' + LineEnding +
    '  object Q: TRESTDWClientSQL' + LineEnding + '    DataBase = Banco' + LineEnding + '    UpdateTableName = ''t''' + LineEnding + '  end' + LineEnding +
    '  object U: TRESTDWUpdateSQL' + LineEnding + '    ModifySQL.Strings = (''update t'')' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  Gravar(vPasta + 'Unit1.lfm',
    'object Form1: TForm1' + LineEnding + '  object Q: TRESTDWClientSQL' + LineEnding + '    UpdateTableName = ''t''' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := '1.4';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'Unit1.pas');
    Conferir(Pos('Banco.PoolerService := ''h'';', vTexto) > 0, 'PoolerService continua como estava');
    Conferir((Pos('RALMigRDWClient', vTexto) > 0) and FileExists(vPasta + 'RALMigRDWClient.pas') and
      (Pos('RALMigRDWClient', LerTudo(vPasta + 'app.dpr')) > 0), 'pela unit RALMigRDWClient, no uses, na pasta e no dpr');
    Conferir(Pos('if not Banco.Active then', vTexto) > 0, 'Not Conn.Active fica como estava');
    Conferir(Pos('if Banco.Active then', vTexto) > 0, 'e Conn.Active tambem');
    Conferir(Pos('Banco.Client.Authentication := nil;', vTexto) > 0, 'rdwAONone virou Authentication := nil');
    Conferir(Pos('Banco.Client.Authentication is TRALClientBasicAuth) then Banco.Client.Authentication := TRALClientBasicAuth.Create(Self)', vTexto) > 0,
      'rdwAOBasic cria o TRALClientBasicAuth quando falta');
    Conferir(Pos('if (Banco.Client.Authentication is TRALClientJWTAuth) then', vTexto) > 0, 'a condicao de Bearer/Token virou o plugin do token');
    Conferir(Pos('RDWUseToken(Banco.Client);', vTexto) > 0, 'rdwAOBearer liga o token no cliente');
    Conferir(Pos('TRALClientBasicAuth(Banco.Client.Authentication).Username := Edit1.Text', vTexto) > 0, 'o cast do Basic virou o plugin do cliente');
    Conferir((Pos('TRALClientJWTAuth(Banco.Client.Authentication).Token := Edit1.Text', vTexto) > 0) and
      (Pos('RALMIG_RDW}', vTexto) = 0), 'o ramo Bearer/Token continua ativo');
    Conferir(Pos('{$IFDEF RALMIG_RDW}' + LineEnding + 'procedure TForm1.Login', StringReplace(vTexto, #10, LineEnding, [rfReplaceAll])) = 0, 'o metodo Login nao foi desativado inteiro');
    Conferir(Pos('{$IFDEF RALMIG_RDW}' + LineEnding + 'procedure TForm1.LeFora', StringReplace(vTexto, #10, LineEnding, [rfReplaceAll])) = 0,
      'nenhum metodo que liga e desliga a conexao foi desativado');
    vTexto := LerTudo(vPasta + 'Unit1.dfm');
    Conferir(Pos('Banco: TRALDBConnection', vTexto) > 0, 'DataBase virou TRALDBConnection');
    Conferir(Pos('PoolerPort', vTexto) = 0, 'PoolerPort saiu');
    Conferir((Pos('BancoClient: TRALClient', vTexto) > 0) and ((Pos('BaseURL.Strings = (', vTexto) > 0) and (Pos('''http://srv:8082''', vTexto) > 0)) and
             (Pos('Client = BancoClient', vTexto) > 0), 'o endereco virou um TRALClient ligado a conexao');
    Conferir(Pos('Q: TRALDBFDMemTable', vTexto) > 0, 'ClientSQL virou TRALDBFDMemTable no dfm');
    Conferir((Pos('RALConnection = Banco', vTexto) > 0) and (Pos('UpdateTable = ', vTexto) > 0), 'DataBase e UpdateTableName renomeados');
    Conferir(Pos('U: TRALDBUpdateSQL', vTexto) > 0, 'UpdateSQL virou TRALDBUpdateSQL');
    vTexto := LerTudo(vPasta + 'Unit1.lfm');
    Conferir(Pos('Q: TRALDBBufDataset', vTexto) > 0, 'ClientSQL virou TRALDBBufDataset no lfm');
  finally
    vMotor.Free;
  end;
end;

{ migrates the RDW project of APasta, from the version ADe }
procedure MigrarRDW(const APasta, ADe: string);
var
  vMotor: TMotorMigracao;
begin
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := APasta;
    vMotor.Origem := 'RDW';
    vMotor.De := ADe;
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    if vMotor.Resultado.Erros.Count > 0 then
      WriteLn('        erro: ', vMotor.Resultado.Erros[0]);
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
  finally
    vMotor.Free;
  end;
end;

procedure MigrarRDW14(const APasta: string);
begin
  MigrarRDW(APasta, '1.4');
end;

{ A migracao rodada de novo sobre o projeto ja migrado nao muda arquivo nenhum:
  nem os do projeto, nem as units de apoio que ela mesma escreveu }
procedure MigrarDeNovo(const APasta, AProjeto: string; const ADe: string = '1.4');
var
  vAntes, vDepois: TStringList;

  procedure Ler(ALista: TStringList);
  var
    vArqs: TStringList;
    vInt: integer;
  begin
    vArqs := TStringList.Create;
    try
      ListarFontes(APasta, vArqs);
      vArqs.Sort;
      for vInt := 0 to vArqs.Count - 1 do
        ALista.Add(vArqs[vInt] + LineEnding + LerTudo(vArqs[vInt]));
    finally
      vArqs.Free;
    end;
  end;

begin
  vAntes := TStringList.Create;
  vDepois := TStringList.Create;
  try
    Ler(vAntes);
    MigrarRDW(APasta, ADe);
    Ler(vDepois);
    Conferir((vAntes.Count > 0) and (vAntes.Text = vDepois.Text), AProjeto + ': rodar de novo nao muda nada');
  finally
    vDepois.Free;
    vAntes.Free;
  end;
end;

{ A marca no comeco de cada modelo e o que faz a segunda migracao deixa-lo em paz }
procedure TestarModelos;
const
  CModelos: array[0..11] of string = ('RALMigRDW', 'RALMigRDWAddress', 'RALMigRDWAuth', 'RALMigRDWClient', 'RALMigRDWClientAuth', 'RALMigRDWData',
    'RALMigRDWDataSet', 'RALMigRDWDatabase', 'RALMigRDWFiles', 'RALMigRDWJSON', 'RALMigRDWTLS', 'RALMigRest');
var
  vInt: integer;
begin
  WriteLn('units de apoio');
  for vInt := 0 to High(CModelos) do
    Conferir(Pos('{ ' + CModelos[vInt] + ' - written by the PascalRAL migrator.', ModeloDeUnit(CModelos[vInt])) = 1,
      CModelos[vInt] + ' comeca com a marca do migrador');
end;

procedure TestarDataset(const ARaiz: string);
const
  NL = LineEnding;
var
  vPasta, vTexto: string;
begin
  WriteLn('rdw: o que o RDW guardava no formulario passa para o codigo');
  vPasta := ARaiz + 'ds14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + NL + 'uses Forms, Unit1 in ''Unit1.pas'' {Form1};' + NL + 'begin end.');
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + NL + 'interface' + NL + 'uses' + NL + '  Classes, Forms, uDWConstsData, uRESTDWPoolerDB, uDWMassiveBuffer;' + NL +
    'type' + NL + '  TForm1 = class(TForm)' + NL + '    Banco: TRESTDWDataBase;' + NL + '    Vendas: TRESTDWClientSQL;' + NL +
    '    Itens: TRESTDWClientSQL;' + NL + '    Cache: TDWMassiveCache;' + NL + '    procedure Grava;' + NL + '  end;' + NL +
    'var' + NL + '  Form1: TForm1;' + NL + 'implementation' + NL + '{$R *.dfm}' + NL +
    'procedure TForm1.Grava;' + NL + 'var' + NL + '  vErro: Boolean;' + NL + '  vMsg: string;' + NL + 'begin' + NL +
    '  Banco.Login := ''u'';' + NL + '  Banco.Password := ''p'';' + NL + '  Itens.BinaryRequest := True;' + NL +
    '  Itens.MasterDataSet := Vendas;' + NL + '  if Cache.MassiveCount > 0 then' + NL +
    '    Banco.ApplyUpdates(Cache, vErro, vMsg);' + NL + '  Vendas.Edit;' + NL + '  Vendas.Post;' + NL + '  Itens.Delete;' + NL +
    'end;' + NL + 'end.');
  Gravar(vPasta + 'Unit1.dfm',
    'object Form1: TForm1' + NL + '  object Banco: TRESTDWDataBase' + NL + '    PoolerService = ''srv''' + NL +
    '    PoolerPort = 8082' + NL + '  end' + NL +
    '  object Vendas: TRESTDWClientSQL' + NL + '    MasterCascadeDelete = True' + NL + '    DataBase = Banco' + NL +
    '    SequenceName = ''GEN_VENDAS''' + NL + '    SequenceField = ''ID''' + NL + '    MassiveCache = Cache' + NL +
    '    UpdateTableName = ''vendas''' + NL + '  end' + NL +
    '  object Itens: TRESTDWClientSQL' + NL + '    MasterDataSet = Vendas' + NL + '    MasterCascadeDelete = False' + NL +
    '    DataBase = Banco' + NL + '    RaiseErrors = False' + NL + '    RelationFields.Strings = (' + NL +
    '      ''ID=ID_VENDA''' + NL + '      ''LOJA=LOJA'')' + NL + '    UpdateTableName = ''itens''' + NL + '  end' + NL +
    '  object Cache: TDWMassiveCache' + NL + '  end' + NL + 'end' + NL);
  MigrarRDW14(vPasta);
  vTexto := LerTudo(vPasta + 'Unit1.pas');
  Conferir(Pos('  RALMigRDWLoaded;', vTexto) > 0, 'o Loaded do formulario chama RALMigRDWLoaded');
  Conferir(Pos('Itens.MasterDataSet := Vendas;', vTexto) > 0, 'MasterDataSet');
  Conferir(Pos('Itens.RelationFields.Text := ''ID=ID_VENDA'' + sLineBreak + ''LOJA=LOJA'';', vTexto) > 0,
    'RelationFields com duas linhas');
  Conferir((Pos('Vendas.SequenceName := ''GEN_VENDAS'';', vTexto) > 0) and
    (Pos('Vendas.SequenceField := ''ID'';', vTexto) > 0), 'a sequencia');
  Conferir((Pos('Itens.MasterCascadeDelete := False;', vTexto) > 0) and (Pos('Vendas.MasterCascadeDelete', vTexto) = 0),
    'MasterCascadeDelete so quando sai do padrao');
  Conferir(Pos('Itens.RaiseErrors := False;', vTexto) > 0, 'RaiseErrors');
  Conferir((Pos('Cache := TDWMassiveCache.Create(Self);', vTexto) > 0) and
    (Pos('Cache := TDWMassiveCache.Create(Self);', vTexto) < Pos('Vendas.MassiveCache := Cache;', vTexto)),
    'o cache massivo nasce antes de ser ligado');
  Conferir((Pos('Banco.Login := ''u'';', vTexto) > 0) and (Pos('Banco.ApplyUpdates(Cache, vErro, vMsg);', vTexto) > 0) and
    (Pos('RALMIG_RDW}', vTexto) = 0), 'Login, Password e ApplyUpdates do cache continuam no codigo');
  Conferir(Pos('BinaryRequest', vTexto) = 0, 'BinaryRequest sai do codigo');
  Conferir((Pos('  Vendas.Post;', vTexto) > 0) and (Pos('  Itens.Delete;', vTexto) > 0),
    'o Post e o Delete do dataset nao sao os do cliente REST: continuam ativos');
  vTexto := LerTudo(vPasta + 'Unit1.dfm');
  Conferir((Pos('MasterDataSet', vTexto) = 0) and (Pos('RelationFields', vTexto) = 0) and (Pos('Sequence', vTexto) = 0) and
    (Pos('MassiveCache', vTexto) = 0), 'nada disso fica no dfm');
  MigrarDeNovo(vPasta, 'cliente de banco');
end;

{ O login por codigo da 1.4 (OnGetToken no servidor, OnBeforeGetToken e as opcoes no cliente) e o que o RAL
  tem com outro nome dentro de um evento }
procedure TestarLogin(const ARaiz: string);
const
  NL = LineEnding;
var
  vPasta, vTexto: string;
begin
  WriteLn('rdw: login por codigo');
  vPasta := ARaiz + 'login14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + NL + 'uses Forms, uDM in ''uDM.pas'' {DM: TDataModule}, uCli in ''uCli.pas'' {Cli};' + NL + 'begin end.');
  Gravar(vPasta + 'uDM.pas',
    'unit uDM;' + NL + 'interface' + NL + 'uses' + NL + '  Classes, uDWDatamodule, uDWJSONObject, uDWConsts, uDWJSONTools, ServerUtils, uRESTDWServerEvents;' + NL +
    'type' + NL + '  TDM = class(TServerMethodDataModule)' + NL +
    '    procedure DMGetToken(Welcomemsg, AccessTag: string; Params: TDWParams; AuthOptions: TRDWAuthTokenParam;' + NL +
    '      var ErrorCode: Integer; var ErrorMessage: string; var TokenID: string; var Accept: Boolean);' + NL +
    '    procedure Arquivo(const Params: TDWParams; var ContentType: string; var Result: TMemoryStream; const RequestType: TRequestType);' + NL +
    '    procedure Resposta(const RequestID, SourceSession: string; const Params: TDWParams);' + NL + '  end;' + NL +
    'implementation' + NL + '{$R *.dfm}' + NL +
    'procedure TDM.DMGetToken(Welcomemsg, AccessTag: string; Params: TDWParams; AuthOptions: TRDWAuthTokenParam;' + NL +
    '  var ErrorCode: Integer; var ErrorMessage: string; var TokenID: string; var Accept: Boolean);' + NL +
    'begin' + NL + '  Accept := DecodeStrings(Params.ItemsString[''s''].AsString, csUndefined) = ''x'';' + NL +
    '  if Accept then' + NL + '    TokenID := AuthOptions.GetToken(''{"id":1}'')' + NL + '  else' + NL +
    '    ErrorMessage := cInvalidAuth;' + NL + 'end;' + NL +
    'procedure TDM.Arquivo(const Params: TDWParams; var ContentType: string; var Result: TMemoryStream; const RequestType: TRequestType);' + NL +
    'var' + NL + '  vValor: DWLongDouble;' + NL +
    'begin' + NL + '  Result := TMemoryStream.Create;' + NL + '  Result.LoadFromFile(Params.ItemsString[''n''].AsString);' + NL + 'end;' + NL +
    'procedure TDM.Resposta(const RequestID, SourceSession: string; const Params: TDWParams);' + NL +
    'begin' + NL + '  WriteLn(RequestID + SourceSession);' + NL + 'end;' + NL + 'end.');
  Gravar(vPasta + 'uDM.dfm', 'object DM: TDM' + NL + '  OnGetToken = DMGetToken' + NL + 'end' + NL);
  Gravar(vPasta + 'uCli.pas',
    'unit uCli;' + NL + 'interface' + NL + 'uses' + NL + '  Classes, Forms, uDWConsts, uDWJSONObject, uRESTDWBase, ServerUtils;' + NL +
    'type' + NL + '  TCli = class(TForm)' + NL + '    Pooler: TRESTClientPooler;' + NL +
    '    procedure PoolerBeforeGetToken(Welcomemsg, AccessTag: string; Params: TDWParams);' + NL +
    '    procedure Troca;' + NL + '  end;' + NL + 'implementation' + NL + '{$R *.dfm}' + NL +
    'procedure TCli.PoolerBeforeGetToken(Welcomemsg, AccessTag: string; Params: TDWParams);' + NL +
    'begin' + NL + '  Params.CreateParam(''usuario'', ''ana'');' + NL + 'end;' + NL +
    'procedure TCli.Troca;' + NL + 'begin' + NL +
    '  if Pooler.AuthenticationOptions.AuthorizationOption in [rdwAOBasic, rdwAOBearer, rdwAOToken] then' + NL +
    '    Pooler.AuthenticationOptions.AuthorizationOption := rdwAOToken;' + NL +
    '  TRDWAuthOptionTokenClient(Pooler.AuthenticationOptions.OptionParams).TokenRequestType := rdwtRequest;' + NL +
    '  Caption := TRDWAuthOptionTokenClient(Pooler.AuthenticationOptions.OptionParams).Secrets;' + NL +
    'end;' + NL + 'end.');
  Gravar(vPasta + 'uCli.dfm',
    'object Cli: TCli' + NL + '  object Pooler: TRESTClientPooler' + NL + '    Host = ''srv''' + NL + '    Port = 8082' + NL +
    '    AuthenticationOptions.AuthorizationOption = rdwAOBearer' + NL +
    '    AuthenticationOptions.OptionParams.GetTokenEvent = ''Entra''' + NL +
    '    AuthenticationOptions.OptionParams.AutoGetToken = False' + NL +
    '    OnBeforeGetToken = PoolerBeforeGetToken' + NL + '  end' + NL + 'end' + NL);
  MigrarRDW14(vPasta);
  vTexto := LerTudo(vPasta + 'uDM.pas');
  Conferir(Pos('ARequest: TRALRequest; AResponse: TRALResponse; AuthOptions: TRALMigRDWToken;', vTexto) > 0, 'a assinatura do OnGetToken');
  Conferir((Pos('RALMigRDWAuth', vTexto) > 0) and FileExists(vPasta + 'RALMigRDWAuth.pas'), 'com a unit do tipo');
  Conferir(Pos('RDWDecode(ARequest.Params.Get[''s''].AsString)', vTexto) > 0, 'DecodeStrings perde o charset');
  Conferir(Pos('ErrorMessage := cRDWInvalidAuth;', vTexto) > 0, 'a mensagem da recusa');
  Conferir(Pos('TMemoryStream.Create', vTexto) = 0, 'Result := TMemoryStream.Create sai');
  Conferir(Pos('AResponse.Answer(ARequest.Params.Get[''n''].AsString)', vTexto) > 0, 'e o arquivo e a resposta');
  Conferir(Pos('vValor: Extended;', vTexto) > 0, 'DWLongDouble virou Extended');
  Conferir(Pos('procedure TDM.Resposta(ARequest', vTexto) = 0, 'evento com dois textos e Params nao e um OnBeforeGetToken');
  vTexto := LerTudo(vPasta + 'uCli.pas');
  Conferir(Pos('PoolerBeforeGetToken(ARequest: TRALRequest);', vTexto) > 0, 'a assinatura do OnBeforeGetToken');
  Conferir(Pos('ARequest.Params.AddParam(''usuario'', ''ana'', rpkFIELD);', vTexto) > 0, 'CreateParam virou campo do pedido');
  Conferir(Pos('if (Pooler.Authentication is TRALClientBasicAuth) or (Pooler.Authentication is TRALClientJWTAuth) then', vTexto) > 0,
    'o conjunto de logins virou um teste para cada plugin');
  Conferir(Pos('RDWUseToken(Pooler)', vTexto) > 0, 'rdwAOToken liga o token');
  Conferir((Pos('TRALClientJWTAuth(Pooler.Authentication).Secrets', vTexto) > 0) and
    (Pos('TRALClientJWTAuth(Pooler.Authentication).TokenRequestType := rdwtRequest', vTexto) > 0), 'as opcoes do token');
  Conferir(Pos('RALMIG_RDW}', vTexto) = 0, 'nada do cliente foi desativado');
  vTexto := LerTudo(vPasta + 'uCli.dfm');
  Conferir((Pos('object PoolerToken: TRALClientJWTAuth', vTexto) > 0) and (Pos('Authentication = PoolerToken', vTexto) > 0),
    'o plugin do token no formulario');
  Conferir((Pos('Route = ''Entra''', vTexto) > 0) and (Pos('AutoGetToken = False', vTexto) > 0) and
    (Pos('OnBeforeGetToken = PoolerBeforeGetToken', vTexto) > 0), 'com a rota, o AutoGetToken e o evento');
  MigrarDeNovo(vPasta, 'login por codigo');
end;

{ O que a 2.1 tem de seu: o Authenticator, Host e Port do cliente, streams nos parametros e o SendEvent curto }
procedure Testar21(const ARaiz: string);
const
  NL = LineEnding;
var
  vPasta, vTexto: string;
begin
  WriteLn('rdw 2.1: Authenticator, endereco e streams');
  vPasta := ARaiz + 'dois1' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + NL + 'uses Forms, uF in ''uF.pas'' {F};' + NL + 'begin end.');
  Gravar(vPasta + 'uF.pas',
    'unit uF;' + NL + 'interface' + NL + 'uses' + NL + '  Classes, Forms, uRESTDWBasic, uRESTDWIdBase, uRESTDWServerEvents, uRESTDWParams, uRESTDWAuthenticators;' + NL +
    'type' + NL + '  TF = class(TForm)' + NL + '    Srv: TRESTDWIdServicePooler;' + NL + '    Auth: TRESTDWAuthBasic;' + NL +
    '    Cli: TRESTDWIdClientPooler;' + NL + '    Ev: TRESTDWClientEvents;' + NL + '    procedure Liga;' + NL + '    procedure Porta;' + NL + '    procedure Baixa(AStream: TStream);' + NL + '  end;' + NL +
    'implementation' + NL + '{$R *.dfm}' + NL +
    'procedure TF.Liga;' + NL + 'begin' + NL + '  Srv.Authenticator := nil;' + NL + '  Srv.Authenticator := Auth;' + NL +
    '  Cli.Host := ''h'';' + NL + 'end;' + NL +
    'procedure TF.Porta;' + NL + 'begin' + NL + '  Cli.Port := 99;' + NL + 'end;' + NL +
    'procedure TF.Baixa(AStream: TStream);' + NL + 'var' + NL + '  vParams: TRESTDWParams;' + NL + '  vErro: string;' + NL + 'begin' + NL +
    '  Ev.CreateDWParams(''Baixa'', vParams);' + NL + '  Ev.SendEvent(''Baixa'', vParams, vErro);' + NL +
    '  if vErro = '''' then' + NL + '    vParams.ItemsString[''result''].SaveToStream(AStream);' + NL + '  vParams.Free;' + NL + 'end;' + NL + 'end.');
  Gravar(vPasta + 'uF.dfm',
    'object F: TF' + NL + '  object Srv: TRESTDWIdServicePooler' + NL + '    Authenticator = Auth' + NL + '    ServicePort = 8082' + NL + '  end' + NL +
    '  object Auth: TRESTDWAuthBasic' + NL + '    UserName = ''u''' + NL + '    Password = ''p''' + NL + '  end' + NL +
    '  object Cli: TRESTDWIdClientPooler' + NL + '    Host = ''srv''' + NL + '    Port = 8082' + NL + '  end' + NL +
    '  object Ev: TRESTDWClientEvents' + NL + '    ServerEventName = ''TDM.Ev''' + NL + '    RESTClientPooler = Cli' + NL + '    Events = <>' + NL + '  end' + NL + 'end' + NL);
  MigrarRDW(vPasta, '2.1');
  vTexto := LerTudo(vPasta + 'uF.dfm');
  Conferir((Pos('object Auth: TRALServerBasicAuth', vTexto) > 0) and (Pos('Server = Srv', vTexto) > 0), 'o Authenticator virou o plugin ligado ao servidor');
  vTexto := LerTudo(vPasta + 'uF.pas');
  Conferir(Pos('Srv.Authenticator', vTexto) = 0, 'Authenticator trocado no codigo');
  Conferir((Pos('Cli.Host := ''h'';', vTexto) > 0) and (Pos('RALMigRDWAddress', vTexto) > 0) and
    FileExists(vPasta + 'RALMigRDWAddress.pas'), 'Host e Port continuam, pela unit RALMigRDWAddress');
  Conferir(Pos('RDWSendEvent(Cli, ''Baixa'',', vTexto) > 0, 'SendEvent de tres argumentos');
  Conferir(Pos('SaveToStream(', vTexto) > 0, 'o stream do parametro');
  Conferir(Pos('RALMIG_RDW}', vTexto) = 0, 'nada foi desativado');
  MigrarDeNovo(vPasta, 'projeto da 2.1', '2.1');
end;

/// The text only when the condition holds
function TextoSe(ACondicao: boolean; const ATexto: string): string;
begin
  Result := '';
  if ACondicao then
    Result := ATexto;
end;

{ O relatorio do login por token da 2.1: com OnGetToken no projeto o servidor atende, e nada fica para fazer;
  sem ele ninguem recebe token, e o aviso de seguranca tem de sair }
{ the text as it is, line breaks included }
procedure GravarBytes(const ACaminho, ATexto: string);
var
  vArq: TFileStream;
begin
  ForceDirectories(ExtractFilePath(ACaminho));
  vArq := TFileStream.Create(ACaminho, fmCreate);
  try
    vArq.WriteBuffer(ATexto[1], Length(ATexto));
  finally
    vArq.Free;
  end;
end;

function LerBytes(const ACaminho: string): string;
var
  vArq: TFileStream;
begin
  Result := '';
  vArq := TFileStream.Create(ACaminho, fmOpenRead);
  try
    SetLength(Result, vArq.Size);
    vArq.ReadBuffer(Result[1], vArq.Size);
  finally
    vArq.Free;
  end;
end;

{ A server inside a web module: Command stays, a CGI needs a written key; the first unit of
  a Lazarus program becomes cthreads; a disabled declaration goes with its directives }
procedure TestarModuloWeb(const ARaiz: string);
const
  NL = #13#10;
var
  vMotor: TMotorMigracao;
  vPasta, vPas, vPrg, vExt, vClasse: string;
  vLaz, vAviso: boolean;
  vInt: integer;
begin
  WriteLn('rdw: servidor dentro de um modulo web');
  for vLaz := False to True do
  begin
    vPasta := ARaiz + 'web' + BoolToStr(vLaz, 'l', 'd') + PathDelim;
    vExt := TextoSe(not vLaz, 'dfm') + TextoSe(vLaz, 'lfm');
    vPrg := vPasta + 'app.' + TextoSe(not vLaz, 'dpr') + TextoSe(vLaz, 'lpr');
    vClasse := TextoSe(not vLaz, 'TRALWebBrokerServer') + TextoSe(vLaz, 'TRALWebModuleServer');
    GravarBytes(vPrg, 'program app;' + NL + 'uses' + NL + '  uW in ''uW.pas'';' + NL + 'begin' + NL + 'end.' + NL);
    GravarBytes(vPasta + 'uW.pas', 'unit uW;' + NL + 'interface' + NL + 'uses' + NL +
      '  Classes, SysUtils, HTTPApp, uRESTDWBase, uDWJSONObject;' + NL +
      'type' + NL + '  TW = class(TWebModule)' + NL + '    Srv: TRESTServiceCGI;' + NL +
      '    procedure Atende(Sender: TObject; Request: TWebRequest; Response: TWebResponse; var Handled: Boolean);' + NL +
      '    function Conta(var Params: TDWParams): string; Overload; virtual;' + NL + '  end;' + NL +
      'implementation' + NL + '{$R *.' + vExt + '}' + NL +
      'procedure TW.Atende(Sender: TObject; Request: TWebRequest; Response: TWebResponse; var Handled: Boolean);' + NL +
      'begin' + NL + '  Srv.Command(Request, Response, Handled);' + NL + 'end;' + NL +
      'function TW.Conta(var Params: TDWParams): string;' + NL + 'begin' + NL + '  Result := Params.ToJSON;' + NL +
      'end;' + NL + 'end.' + NL);
    GravarBytes(vPasta + 'uW.' + vExt, 'object W: TW' + NL + '  object Srv: TRESTServiceCGI' + NL +
      '    AuthenticationOptions.AuthorizationOption = rdwAOToken' + NL +
      '    AuthenticationOptions.OptionParams.TokenHash = ''RDWTS_HASH0011''' + NL +
      '    RootPath = ''/''' + NL + '  end' + NL + 'end' + NL);
    vMotor := TMotorMigracao.Create;
    try
      vMotor.Pasta := vPasta;
      vMotor.Origem := 'RDW';
      vMotor.De := '1.4';
      vMotor.Para := '2.0';
      vMotor.Idioma := 'pt-BR';
      vMotor.Simular;
      Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
      vAviso := False;
      for vInt := 0 to vMotor.Resultado.ManualCount - 1 do
        vAviso := vAviso or (Pos('em SignSecretKey, sen', vMotor.Resultado.Manuais[vInt].Problema) > 0);
      Conferir(vAviso, 'a chave que cada processo do CGI perde e avisada');
      Conferir(vMotor.Gravar(False), 'grava');
      vPas := LerBytes(vPasta + 'uW.pas');
      Conferir(Pos('Srv: ' + vClasse + ';', vPas) > 0, 'o servidor vira ' + vClasse);
      Conferir(Pos('begin' + NL + '  Srv.Command(Request, Response, Handled);', vPas) > 0, 'o Command continua ativo');
      Conferir((Pos('RALMigRDWWeb', vPas) > 0) and FileExists(vPasta + 'RALMigRDWWeb.pas'), 'com a unit RALMigRDWWeb');
      Conferir(Pos('Overload; virtual;' + NL + '{$ENDIF}', vPas) > 0, 'a declaracao desativada sai com as diretivas');
      Conferir(Pos(#10, StringReplace(vPas, NL, '', [rfReplaceAll])) = 0, 'o arquivo fica com um so fim de linha');
      Conferir((Pos('uses' + NL + '  {$IFDEF UNIX}cthreads,{$ENDIF}', LerBytes(vPrg)) > 0) = vLaz,
        'cthreads so no programa do Lazarus');
    finally
      vMotor.Free;
    end;
  end;
end;

{ The names of the RESTDW2RAL bridge in the login of the client }
procedure TestarLoginDaPonte(const ARaiz: string);
const
  NL = LineEnding;
var
  vMotor: TMotorMigracao;
  vPasta, vPas: string;
begin
  WriteLn('restdw2ral: login do cliente');
  vPasta := ARaiz + 'ponte' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + NL + 'uses Forms, uC in ''uC.pas'' {C};' + NL + 'begin end.');
  Gravar(vPasta + 'uC.pas', 'unit uC;' + NL + 'interface' + NL + 'uses' + NL +
    '  Classes, Forms, uRESTDWAbout, uRESTDWBasic, uRESTDWIdBase;' + NL + 'type' + NL + '  TC = class(TForm)' + NL +
    '    Cli: TRESTDWIdClientPooler;' + NL + '    procedure Entrar;' + NL + '  end;' + NL +
    'implementation' + NL + '{$R *.dfm}' + NL + 'procedure TC.Entrar;' + NL + 'begin' + NL +
    '  Cli.AuthenticationOptions.AuthorizationOption := rdwAOBasic;' + NL +
    '  TRALRESTDWAuthOptionBasic(Cli.AuthenticationOptions.OptionParams).Username := ''ana'';' + NL +
    'end;' + NL + 'end.');
  Gravar(vPasta + 'uC.dfm', 'object C: TC' + NL + '  object Cli: TRESTDWIdClientPooler' + NL +
    '    Host = ''127.0.0.1''' + NL + '    Port = 8082' + NL + '  end' + NL + 'end' + NL);
  vMotor := TMotorMigracao.Create;
  try
    vMotor.Pasta := vPasta;
    vMotor.Origem := 'RDW';
    vMotor.De := 'restdw2ral';
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    Conferir((vMotor.Resultado.Erros.Count = 0) and vMotor.Gravar(False), 'migra sem erro');
    vPas := LerTudo(vPasta + 'uC.pas');
    Conferir((Pos('TRALClientBasicAuth(Cli.Authentication).Username := ''ana'';', vPas) > 0) and
      (Pos('RALMIG_RDW', vPas) = 0), 'TRALRESTDWAuthOptionBasic vira TRALClientBasicAuth');
  finally
    vMotor.Free;
  end;
end;

procedure TestarToken21(const ARaiz: string);
const
  NL = LineEnding;
var
  vMotor: TMotorMigracao;
  vPasta, vEvento: string;
  vCom, vAviso: boolean;
  vInt: integer;
begin
  WriteLn('rdw 2.1: relatorio do login por token');
  for vCom := False to True do
  begin
    vPasta := ARaiz + 'tok21' + BoolToStr(vCom, 'c', 's') + PathDelim;
    vEvento := '';
    if vCom then
      vEvento := '  OnGetToken = DataModuleGetToken' + NL;
    Gravar(vPasta + 'app.dpr', 'program app;' + NL + 'uses Forms, uF in ''uF.pas'' {F}, uD in ''uD.pas'' {D: TServerMethodDataModule};' + NL + 'begin end.');
    Gravar(vPasta + 'uF.pas', 'unit uF;' + NL + 'interface' + NL + 'uses' + NL +
      '  Classes, Forms, uRESTDWIdBase, uRESTDWAuthenticators, uD;' + NL + 'type' + NL + '  TF = class(TForm)' + NL +
      '    Srv: TRESTDWIdServicePooler;' + NL + '    Tok: TRESTDWAuthToken;' + NL + '    procedure FormCreate(Sender: TObject);' + NL + '  end;' + NL +
      'implementation' + NL + '{$R *.dfm}' + NL + 'procedure TF.FormCreate(Sender: TObject);' + NL + 'begin' + NL +
      '  Srv.ServerMethodClass := TD;' + NL + 'end;' + NL + 'end.');
    Gravar(vPasta + 'uF.dfm', 'object F: TF' + NL + '  OnCreate = FormCreate' + NL + '  object Tok: TRESTDWAuthToken' + NL +
      '    AuthDialog = True' + NL + '    TokenRequestType = rdwtHeader' + NL + '    LifeCycle = 30' + NL + '  end' + NL +
      '  object Srv: TRESTDWIdServicePooler' + NL + '    Authenticator = Tok' + NL + '    ServicePort = 8082' + NL + '  end' + NL + 'end' + NL);
    Gravar(vPasta + 'uD.pas', 'unit uD;' + NL + 'interface' + NL + 'uses' + NL +
      '  Classes, SysUtils, uRESTDWDatamodule, uRESTDWParams, uRESTDWAuthenticators;' + NL + 'type' + NL +
      '  TD = class(TServerMethodDataModule)' + NL + TextoSe(vCom,
      '    procedure DataModuleGetToken(Welcomemsg, AccessTag: string; Params: TRESTDWParams; AuthOptions: TRESTDWAuthToken;' + NL +
      '      var ErrorCode: Integer; var ErrorMessage: string; var TokenID: string; var Accept: Boolean);' + NL) + '  end;' + NL +
      'implementation' + NL + '{$R *.dfm}' + NL + TextoSe(vCom,
      'procedure TD.DataModuleGetToken(Welcomemsg, AccessTag: string; Params: TRESTDWParams; AuthOptions: TRESTDWAuthToken;' + NL +
      '  var ErrorCode: Integer; var ErrorMessage: string; var TokenID: string; var Accept: Boolean);' + NL + 'begin' + NL +
      '  Accept := True;' + NL + '  TokenID := AuthOptions.GetToken(''{"id":1}'');' + NL + 'end;' + NL) + 'end.');
    Gravar(vPasta + 'uD.dfm', 'object D: TD' + NL + vEvento + 'end' + NL);
    vMotor := TMotorMigracao.Create;
    try
      vMotor.Pasta := vPasta;
      vMotor.Origem := 'RDW';
      vMotor.De := '2.1';
      vMotor.Para := '2.0';
      vMotor.Idioma := 'pt-BR';
      vMotor.Simular;
      Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
      if vCom then
      begin
        Conferir(vMotor.Resultado.ManualCount = 0, 'com OnGetToken nada fica para fazer a mao');
        Conferir(vMotor.Resultado.ComportamentoCount = 1, 'e o que mudou nos tokens e dito uma vez');
      end
      else
      begin
        vAviso := False;
        for vInt := 0 to vMotor.Resultado.ManualCount - 1 do
          vAviso := vAviso or (Pos('recusa todos os pedidos', vMotor.Resultado.Manuais[vInt].Problema) > 0);
        Conferir(vAviso, 'sem OnGetToken sai o aviso de seguranca');
      end;
    finally
      vMotor.Free;
    end;
  end;
end;

procedure TestarPooler(const ARaiz: string);
const
  NL = LineEnding;
var
  vPasta, vTexto: string;
begin
  WriteLn('rdw: o pooler do servidor');
  vPasta := ARaiz + 'pool14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + NL +
    'uses Forms, Unit1 in ''Unit1.pas'' {Form1}, uDm in ''uDm.pas'' {DM: TServerMethodDataModule};' + NL + 'begin end.');
  Gravar(vPasta + 'uDm.pas',
    'unit uDm;' + NL + 'interface' + NL + 'uses' + NL +
    '  Classes, SysUtils, FireDAC.Comp.Client, uDWDatamodule, uRESTDWPoolerDB, uRESTDWDriverFD;' + NL +
    'type' + NL + '  TDM = class(TServerMethodDataModule)' + NL + '    Pooler: TRESTDWPoolerDB;' + NL +
    '    Driver: TRESTDWDriverFD;' + NL + '    Conn: TFDConnection;' + NL +
    '    procedure ConnBeforeConnect(Sender: TObject);' + NL + '  end;' + NL + 'var' + NL + '  DM: TDM;' + NL +
    'implementation' + NL + '{$R *.dfm}' + NL + 'procedure TDM.ConnBeforeConnect(Sender: TObject);' + NL + 'begin' + NL +
    '  Conn.Params.Values[''Database''] := ''x.fdb'';' + NL + 'end;' + NL + 'end.');
  Gravar(vPasta + 'uDm.dfm',
    'object DM: TDM' + NL + '  object Pooler: TRESTDWPoolerDB' + NL + '    RESTDriver = Driver' + NL +
    '    Compression = True' + NL + '    Active = True' + NL + '  end' + NL +
    '  object Driver: TRESTDWDriverFD' + NL + '    Connection = Conn' + NL + '  end' + NL +
    '  object Conn: TFDConnection' + NL + '    Params.Strings = (' + NL + '      ''DriverID=FB'')' + NL +
    '    BeforeConnect = ConnBeforeConnect' + NL + '  end' + NL + 'end' + NL);
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + NL + 'interface' + NL + 'uses' + NL + '  Classes, Forms, uRESTDWBase, uDm;' + NL + 'type' + NL +
    '  TForm1 = class(TForm)' + NL + '    Srv: TRESTServicePooler;' + NL + '    procedure FormCreate(Sender: TObject);' + NL +
    '  end;' + NL + 'var' + NL + '  Form1: TForm1;' + NL + 'implementation' + NL + '{$R *.dfm}' + NL +
    'procedure TForm1.FormCreate(Sender: TObject);' + NL + 'begin' + NL + '  Srv.ServerMethodClass := TDM;' + NL +
    '  Srv.Active := True;' + NL + 'end;' + NL + 'end.');
  Gravar(vPasta + 'Unit1.dfm',
    'object Form1: TForm1' + NL + '  OnCreate = FormCreate' + NL + '  object Srv: TRESTServicePooler' + NL +
    '    ServicePort = 8082' + NL + '  end' + NL + 'end' + NL);
  MigrarRDW14(vPasta);
  vTexto := LerTudo(vPasta + 'uDm.pas');
  Conferir(FileExists(vPasta + 'RALMigRDWDatabase.pas'), 'a unit do pooler foi escrita ao lado do projeto');
  Conferir(Pos('uses' + NL + '  RALMigRDWDatabase, RALDBFireDAC;', vTexto) > 0,
    'o DataModule sem uses no implementation ganha um so, com as duas units');
  Conferir((Pos('TRESTDWPoolerDB', vTexto) = 0) and (Pos('TRESTDWDriverFD', vTexto) = 0), 'pooler e driver do RDW sairam');
  Conferir(Pos('Conn.Params.Values[''Database''] := ''x.fdb'';', vTexto) > 0, 'a conexao continua com o BeforeConnect dela');
  vTexto := LerTudo(vPasta + 'uDm.dfm');
  Conferir((Pos('Conn: TFDConnection', vTexto) > 0) and (Pos('TRESTDW', vTexto) = 0), 'no dfm fica so a conexao');
  vTexto := LerTudo(vPasta + 'RALMigRDWDatabase.pas');
  Conferir((Pos('AllowAnySQL := True', vTexto) = 0) and (Pos('OnValidateSQL := AOnValidateSQL', vTexto) > 0),
    'o SQL do cliente fica recusado, como no RAL, ate o projeto passar um OnValidateSQL');
  MigrarDeNovo(vPasta, 'servidor de banco');
end;

procedure TestarEventosCliente(const ARaiz: string);
const
  NL = LineEnding;
var
  vPasta, vTexto: string;
begin
  WriteLn('rdw: SendEvent do cliente');
  vPasta := ARaiz + 'evc14' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + NL + 'uses Forms, Unit1 in ''Unit1.pas'' {Form1};' + NL + 'begin end.');
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + NL + 'interface' + NL + 'uses' + NL +
    '  Classes, SysUtils, Forms, uDWJSONObject, uRESTDWBase, uRESTDWServerEvents;' + NL + 'type' + NL +
    '  TForm1 = class(TForm)' + NL + '    Cli: TRESTClientPooler;' + NL + '    Eventos: TDWClientEvents;' + NL +
    '    procedure Hora;' + NL + '  end;' + NL + 'var' + NL + '  Form1: TForm1;' + NL + 'implementation' + NL + '{$R *.dfm}' + NL +
    'procedure TForm1.Hora;' + NL + 'var' + NL + '  dwParams: TDWParams;' + NL + '  vNativo, vErro: string;' + NL + 'begin' + NL +
    '  Eventos.CreateDWParams(''servertime'', dwParams);' + NL + '  dwParams.ItemsString[''entrada''].AsString := ''x'';' + NL +
    '  Eventos.SendEvent(''servertime'', dwParams, vErro, vNativo);' + NL + '  if vErro = '''' then' + NL +
    '    Caption := dwParams.ItemsString[''result''].AsString;' + NL + '  FreeAndNil(dwParams);' + NL + 'end;' + NL + 'end.');
  Gravar(vPasta + 'Unit1.dfm',
    'object Form1: TForm1' + NL + '  object Cli: TRESTClientPooler' + NL + '    Host = ''srv''' + NL + '    Port = 8082' + NL +
    '  end' + NL + '  object Eventos: TDWClientEvents' + NL + '    ServerEventName = ''TDM.Eventos''' + NL +
    '    RESTClientPooler = Cli' + NL + '    Events = <' + NL + '      item' + NL + '        Routes = [crAll]' + NL +
    '        DWParams = <' + NL + '          item' + NL + '            ObjectDirection = odOUT' + NL +
    '            ObjectValue = ovString' + NL + '            ParamName = ''result''' + NL + '          end' + NL +
    '          item' + NL + '            ObjectDirection = odIN' + NL + '            ObjectValue = ovString' + NL +
    '            ParamName = ''entrada''' + NL + '          end>' + NL + '        JsonMode = jmDataware' + NL +
    '        Name = ''servertime''' + NL + '      end>' + NL + '  end' + NL + 'end' + NL);
  MigrarRDW14(vPasta);
  vTexto := LerTudo(vPasta + 'Unit1.pas');
  Conferir(Pos('RDWSendEvent(', vTexto) > 0, 'o erro vem de RDWSendEvent');
  Conferir(Pos('RDWParam(', vTexto) > 0, 'o retorno vem de RDWParam');
  Conferir((Pos('RALMigRDWJSON', vTexto) > 0) and FileExists(vPasta + 'RALMigRDWJSON.pas'),
    'com a unit de apoio no uses e na pasta');
  Conferir(Pos('.SendEvent', vTexto) = 0, 'SendEvent virou chamada pelo TRALClient');
  MigrarDeNovo(vPasta, 'cliente de eventos');
end;

procedure TestarDoisProjetos(const ARaiz: string);
const
  NL = LineEnding;
var
  vPasta: string;

  procedure Projeto(const ANome: string);
  var
    vBase: string;
  begin
    vBase := vPasta + ANome + PathDelim;
    Gravar(vBase + ANome + '.dpr', 'program ' + ANome + ';' + NL +
      'uses Forms, U' + ANome + ' in ''U' + ANome + '.pas'' {F};' + NL + 'begin end.');
    Gravar(vBase + 'U' + ANome + '.pas', 'unit U' + ANome + ';' + NL + 'interface' + NL + 'uses' + NL +
      '  Classes, Forms, uRESTDWPoolerDB;' + NL + 'type' + NL + '  TF = class(TForm)' + NL + '    Banco: TRESTDWDataBase;' + NL +
      '    procedure Abre;' + NL + '  end;' + NL + 'implementation' + NL + '{$R *.dfm}' + NL + 'procedure TF.Abre;' + NL +
      'begin' + NL + '  Banco.Active := True;' + NL + 'end;' + NL + 'end.');
    Gravar(vBase + 'U' + ANome + '.dfm', 'object F: TF' + NL + '  object Banco: TRESTDWDataBase' + NL +
      '    PoolerPort = 8082' + NL + '  end' + NL + 'end' + NL);
  end;

  function Aponta(const ANome: string): boolean;
  begin
    Result := FileExists(vPasta + ANome + PathDelim + 'RALMigRDWClient.pas') and
      (Pos('RALMigRDWClient', LerTudo(vPasta + ANome + PathDelim + ANome + '.dpr')) > 0);
  end;

begin
  WriteLn('rdw: dois projetos na mesma pasta');
  vPasta := ARaiz + 'dois14' + PathDelim;
  Projeto('um');
  Projeto('dois');
  MigrarRDW14(vPasta);
  Conferir(Aponta('um') and Aponta('dois'), 'cada projeto recebe a sua unit de apoio, e o dpr aponta para ela');
end;

procedure TestarRestdw2ral(const ARaiz: string);
var
  vMotor: TMotorMigracao;
  vPasta, vTexto: string;
  vEvid: TStringList;
begin
  WriteLn('restdw2ral -> RAL 2.0');
  vPasta := ARaiz + 'sh' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + LineEnding + 'uses Forms, RALRESTDWModule in ''RALRESTDWModule.pas'', Unit1 in ''Unit1.pas'';' + LineEnding + 'begin end.');
  Gravar(vPasta + 'Unit1.pas',
    'unit Unit1;' + LineEnding + 'interface' + LineEnding + 'uses' + LineEnding +
    '  Classes, RALRESTDWCompat, RALRESTDWIndyPooler;' + LineEnding + 'type' + LineEnding + '  TF = class(TForm)' + LineEnding +
    '    procedure OlaReplyEvent(var Params: TRESTDWParams; var Result: string);' + LineEnding + '  end;' + LineEnding +
    'implementation' + LineEnding +
    'procedure TF.OlaReplyEvent(var Params: TRESTDWParams; var Result: string);' + LineEnding + 'begin' + LineEnding +
    '  Result := Params.ItemsString[''a''].AsString;' + LineEnding + 'end;' + LineEnding + 'end.');
  Gravar(vPasta + 'Unit1.dfm',
    'object F: TF' + LineEnding + '  object Srv: TRALRESTDWIndyServicePooler' + LineEnding + '    ServicePort = 8082' + LineEnding + '  end' + LineEnding +
    '  object Cli: TRALRESTDWClient' + LineEnding + '    RequestTimeOut = 5000' + LineEnding + '  end' + LineEnding + 'end' + LineEnding);
  vMotor := TMotorMigracao.Create;
  vEvid := TStringList.Create;
  try
    vMotor.Pasta := vPasta;
    Conferir(vMotor.DetectarFramework(vEvid), 'detecta o framework');
    Conferir((vMotor.Origem = 'RDW') and (vMotor.De = 'restdw2ral'), 'origem RDW, geracao restdw2ral (' + vMotor.Origem + ' ' + vMotor.De + ')');
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    if vMotor.Resultado.Erros.Count > 0 then
      WriteLn('        erro: ', vMotor.Resultado.Erros[0]);
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'Unit1.dfm');
    Conferir(Pos('Srv: TRALIndyServer', vTexto) > 0, 'a casca do servidor virou TRALIndyServer');
    Conferir(Pos('Cli: TRALClient', vTexto) > 0, 'a casca do cliente virou TRALClient');
    vTexto := LerTudo(vPasta + 'Unit1.pas');
    Conferir(Pos('RALRESTDW', vTexto) = 0, 'units da casca fora do uses');
    Conferir(Pos('AResponse.ResponseText := ARequest.Params.Get[''a''].AsString', vTexto) > 0, 'handler reescrito');
    vTexto := LerTudo(vPasta + 'app.dpr');
    Conferir(Pos('RALRESTDWModule', vTexto) = 0, 'app.dpr: unit da casca fora');
  finally
    vEvid.Free;
    vMotor.Free;
  end;
end;

{ A project made on RESTDW2RAL itself (tests/modulos/casca), with RAL 1.x around it }
procedure TestarCasca(const ARaiz: string);
const
  CArquivos: array[0..6] of string = ('app.dpr', 'uSrv.pas', 'uSrv.dfm', 'uDM.pas', 'uDM.dfm', 'uCli.pas', 'uCli.dfm');
var
  vMotor: TMotorMigracao;
  vPasta, vOrigem, vTexto: string;
  vEvid: TStringList;
  vInt, vSQL: integer;
  vEnvio: boolean;

  function Tem(const ATrecho: string): boolean;
  begin
    Result := Pos(ATrecho, vTexto) > 0;
  end;

begin
  WriteLn('restdw2ral: modulo, OnAuthRequest, cliente e datasets');
  vPasta := ARaiz + 'casca' + PathDelim;
  vOrigem := ExtractFilePath(ExcludeTrailingPathDelimiter(AcharPastaMigrador)) + SetDirSeparators('tests/modulos/casca/');
  for vInt := 0 to High(CArquivos) do
    Gravar(vPasta + CArquivos[vInt], LerTudo(vOrigem + CArquivos[vInt]));
  vMotor := TMotorMigracao.Create;
  vEvid := TStringList.Create;
  try
    vMotor.Pasta := vPasta;
    Conferir(vMotor.DetectarFramework(vEvid) and (vMotor.De = 'restdw2ral'), 'reconhece o RESTDW2RAL');
    vMotor.Para := '2.0';
    vMotor.Idioma := 'pt-BR';
    vMotor.Simular;
    if vMotor.Resultado.Erros.Count > 0 then
      WriteLn('        erro: ', vMotor.Resultado.Erros[0]);
    Conferir(vMotor.Resultado.Erros.Count = 0, 'simula sem erro');
    vSQL := 0;
    for vInt := 0 to vMotor.Resultado.ManualCount - 1 do
      if vMotor.Resultado.Manuais[vInt].Regra = '2.0/dbmodule-sql-do-cliente' then
        Inc(vSQL);
    Conferir(vSQL = 1, 'avisa uma vez que o TRALDBModule recusa o SQL do cliente (' + IntToStr(vSQL) + ')');
    vEnvio := False;
    for vInt := 0 to vMotor.Resultado.ComportamentoCount - 1 do
      vEnvio := vEnvio or (vMotor.Resultado.Comportamentos[vInt].Id = 'restdw2ral-sendevent');
    Conferir(vEnvio, 'avisa que o SendEvent recusado agora responde False');
    Conferir(vMotor.Gravar(False), 'grava');
    vTexto := LerTudo(vPasta + 'uSrv.dfm');
    Conferir(Tem('TRALCORSPlugin'), 'o CORSOptions do RAL 1.x virou o plugin');
    Conferir(not Tem('TRALRESTDW'), 'o TRALRESTDWModule saiu do formulario');
    vTexto := LerTudo(vPasta + 'uSrv.pas');
    Conferir(Tem('TDM.LigarAoServidor(Srv, ''/api'')'), 'o DataModule e ligado ao servidor, com o Domain');
    Conferir(not Tem('RALRESTDW'), 'uSrv sem RESTDW2RAL');
    vTexto := LerTudo(vPasta + 'uDM.pas');
    Conferir(Tem('AddAuthRequest(''ola'', ''OlaAuth'')'), 'o OnAuthRequest confere antes do evento');
    Conferir(Tem('procedure TDM.OlaAuth(ARequest: TRALRequest;'), 'assinatura do OnAuthRequest');
    Conferir(Tem('AResponse.Params.AddParam(''total'''), 'o parametro de saida vai na resposta');
    Conferir(Tem('SysUtils'), 'a unit que ganhou IntToStr ganhou SysUtils');
    Conferir(not Tem('RALRESTDW'), 'uDM sem RESTDW2RAL');
    vTexto := LerTudo(vPasta + 'uCli.pas');
    Conferir(Tem('RDWSendEvent(Cli, ''api/ola'''), 'o SendEvent vai para a rota do ModuleRoute');
    Conferir(Tem('procedure TC.Erro(ASuccess: Boolean; const AError: string);'), 'o OnGetDataError recebe string');
    Conferir(Tem('QMae.SortFields := ''nome'';') and Tem('QMae.SortOrder := soDesc;'), 'a ordenacao passa para o codigo');
    Conferir(Tem('QFilha.CacheUpdateRecords := False;') and Tem('QFilha.MasterFields := ''id'';'),
      'o envio imediato e o MasterFields passam para o codigo');
    Conferir(not Tem('MasterCascadeDelete'), 'o MasterCascadeDelete, sem efeito no RESTDW2RAL, nao passa a valer');
    Conferir(Tem('QMae.RaiseErrors := False;'), 'com o OnGetDataError o erro continua so no evento');
    Conferir(Tem('QMae.RefreshData;'), 'RefreshData continua');
    Conferir(not Tem('RALRESTDW') and not Tem('RALMIG_RDW'), 'uCli sem RESTDW2RAL e sem metodo desativado');
  finally
    vEvid.Free;
    vMotor.Free;
  end;

  vMotor := TMotorMigracao.Create;
  vEvid := TStringList.Create;
  try
    vMotor.Pasta := vPasta;
    Conferir(not vMotor.DetectarFramework(vEvid), 'o projeto migrado nao e mais reconhecido como RESTDW2RAL');
  finally
    vEvid.Free;
    vMotor.Free;
  end;
end;

procedure Corpus(const APasta: string);
var
  vDet: TDeteccaoFramework;
  vVers: string;
  vMisto: boolean;
  vLinhas: TStringList;
  vInt: integer;
begin
  vDet := Detectar(APasta, vVers, vMisto);
  try
    WriteLn(APasta, ' -> ', vDet.Versao, ' [', vVers, ']', ' evidencias=', vDet.Count, ' misto=', vMisto);
    vLinhas := TStringList.Create;
    try
      vDet.Linhas(vLinhas);
      for vInt := 0 to vLinhas.Count - 1 do
        if vInt < 4 then
          WriteLn('     ', vLinhas[vInt]);
    finally
      vLinhas.Free;
    end;
  finally
    vDet.Free;
  end;
end;

var
  vRaiz: string;
  vInt: integer;
{ RAL 1.2 -> 2.0: the packages the units moved to enter the requires of the .dpk
  and the DCCReference of its .dproj, the two lists the IDE keeps }
procedure TestarRequires(const ARaiz: string);
const
  E = LineEnding;
var
  vPasta: string;

  procedure Pacote(const ANome, ARequires, AUnit, AUses: string);
  var
    vItens: TStringList;
    vInt: integer;
    vRefs: string;
  begin
    Gravar(vPasta + ANome + '.dpk', 'package ' + ANome + ';' + E + E + 'requires' + E + '  ' +
      StringReplace(ARequires, ',', ',' + E + '  ', [rfReplaceAll]) + ';' + E + E +
      'contains' + E + '  ' + AUnit + ' in ''' + AUnit + '.pas'';' + E + E + 'end.');
    Gravar(vPasta + AUnit + '.pas', 'unit ' + AUnit + ';' + E + 'interface' + E + 'uses' + E +
      '  Classes, ' + AUses + ';' + E + 'implementation' + E + 'end.');
    vRefs := '';
    vItens := TStringList.Create;
    try
      vItens.CommaText := ARequires;
      for vInt := 0 to vItens.Count - 1 do
        vRefs := vRefs + '    <DCCReference Include="' + vItens[vInt] + '.dcp"/>' + E;
    finally
      vItens.Free;
    end;
    Gravar(vPasta + ANome + '.dproj', '<Project>' + E + '  <PropertyGroup>' + E +
      '    <MainSource>' + ANome + '.dpk</MainSource>' + E +
      '    <DCC_UsePackage>rtl;$(DCC_UsePackage)</DCC_UsePackage>' + E +
      '  </PropertyGroup>' + E + '  <ItemGroup>' + E +
      '    <DelphiCompile Include="$(MainSource)">' + E +
      '      <MainSource>MainSource</MainSource>' + E + '    </DelphiCompile>' + E + vRefs +
      '    <DCCReference Include="' + AUnit + '.pas"/>' + E + '  </ItemGroup>' + E + '</Project>');
  end;

  procedure ConferirPacote(const ANome, ATem, ANaoTem: string);
  var
    vItens: TStringList;
    vInt: integer;
    vDpk, vDproj: string;
  begin
    vDpk := LerTudo(vPasta + ANome + '.dpk');
    vDproj := LerTudo(vPasta + ANome + '.dproj');
    vItens := TStringList.Create;
    try
      vItens.CommaText := ATem;
      for vInt := 0 to vItens.Count - 1 do
      begin
        Conferir(Pos(vItens[vInt], vDpk) > 0, ANome + '.dpk exige ' + vItens[vInt]);
        Conferir((Pos('"' + vItens[vInt] + '.dcp"', vDproj) > 0) and
          (Pos('"' + vItens[vInt] + '.dcp"', vDproj) = RPos('"' + vItens[vInt] + '.dcp"', vDproj)),
          ANome + '.dproj referencia ' + vItens[vInt] + ' uma vez');
      end;
      vItens.CommaText := ANaoTem;
      for vInt := 0 to vItens.Count - 1 do
        Conferir((Pos(vItens[vInt], vDpk) = 0) and (Pos(vItens[vInt], vDproj) = 0),
          ANome + ': ' + vItens[vInt] + ' nao aparece');
    finally
      vItens.Free;
    end;
  end;

  function Migrar: integer;
  var
    vMotor: TMotorMigracao;
    vLista: TList;
    vInt: integer;
  begin
    vMotor := TMotorMigracao.Create;
    vLista := TList.Create;
    try
      vMotor.Pasta := vPasta;
      vMotor.De := '1.2';
      vMotor.Para := '2.0';
      vMotor.Idioma := 'pt-BR';
      vMotor.Simular;
      for vInt := 0 to vMotor.Resultado.Erros.Count - 1 do
        WriteLn('        erro: ', vMotor.Resultado.Erros[vInt]);
      Conferir(vMotor.Resultado.Erros.Count = 0, 'migra sem erro');
      vMotor.Conjunto.ListarAlterados(vLista);
      Result := vLista.Count;
      if Result > 0 then
        Conferir(vMotor.Gravar(False), 'grava');
    finally
      vLista.Free;
      vMotor.Free;
    end;
  end;

begin
  WriteLn('RAL 1.2 -> 2.0: pacotes novos no requires');
  // o PascalRAL direto na lista, e um pacote que mudou de nome
  vPasta := ARaiz + 'rq1' + PathDelim;
  Pacote('MeuServidor', 'rtl,PascalRAL,RALDBFireDACLink', 'USrv',
    'RALServer, RALAuthentication, RALSwaggerModule, RALDBFireDAC');
  Conferir(Migrar > 0, 'o pacote muda');
  ConferirPacote('MeuServidor', 'PascalRAL,RALPluginAuthPackage,RALModuleSwaggerPackage,' +
    'RALDBFireDACPackage', 'RALDBFireDACLink,RALStoragePackage');
  Conferir(Migrar = 0, 'a segunda rodada nao muda nada');
  // o PascalRAL vem por outro pacote do usuario
  vPasta := ARaiz + 'rq2' + PathDelim;
  Pacote('MeusStorages', 'rtl,MinhaBase', 'USto', 'RALStorageJSON, RALWebModule');
  Conferir(Migrar > 0, 'o pacote sem RAL no requires tambem muda');
  ConferirPacote('MeusStorages', 'MinhaBase,RALStoragePackage,RALModuleWebPackage',
    'RALPluginAuthPackage');
  // a pagina de status do usuario passa como estava
  vPasta := ARaiz + 'rq3' + PathDelim;
  Gravar(vPasta + 'app.dpr', 'program app;' + E + 'uses' + E + '  UForm in ''UForm.pas'' {Form1};' +
    E + 'begin end.');
  Gravar(vPasta + 'UForm.pas', 'unit UForm;' + E + 'interface' + E + 'uses' + E +
    '  Classes, RALServer, RALIndyServer;' + E + 'type' + E + '  TForm1 = class(TForm)' + E +
    '    Srv: TRALIndyServer;' + E + '  end;' + E + 'implementation' + E + '{$R *.dfm}' + E + 'end.');
  Gravar(vPasta + 'UForm.dfm', 'object Form1: TForm1' + E + '  object Srv: TRALIndyServer' + E +
    '    CompressType = ctGZip' + E + '    ServerStatus.Strings = (' + E +
    '      ''<h4>Engine: %ralengine%</h4>'')' + E + '    ShowServerStatus = True' + E + '  end' + E + 'end' + E);
  Conferir(Migrar > 0, 'o formulario muda');
  Conferir((Pos('ServerStatus.Strings = (', LerTudo(vPasta + 'UForm.dfm')) > 0) and
    (Pos('%ralengine%', LerTudo(vPasta + 'UForm.dfm')) > 0) and
    (Pos('ShowServerStatus = True', LerTudo(vPasta + 'UForm.dfm')) > 0),
    'o ServerStatus do usuario fica');
end;

begin
  if (ParamCount >= 2) and (ParamStr(1) = '--corpus') then
  begin
    for vInt := 2 to ParamCount do
      Corpus(IncludeTrailingPathDelimiter(ParamStr(vInt)));
    Exit;
  end;
  WriteLn('modulos: ', QuantidadeModulos, ' modulo(s) registrado(s)');
  Conferir(BuscarModulo(ModuloRDW) <> nil, 'o modulo rdw esta registrado');
  TestarNomes;
  TestarModelos;
  vRaiz := IncludeTrailingPathDelimiter(GetTempDir) + 'ralmig-modulos-' + IntToStr(GetProcessID) + PathDelim;
  try
    TestarSintetico(vRaiz);
    TestarRemocao(vRaiz);
    TestarRequires(vRaiz);
    TestarPlugins21(vRaiz);
    TestarHandlers(vRaiz);
    TestarBanco(vRaiz);
    TestarDataset(vRaiz);
    TestarPooler(vRaiz);
    TestarLogin(vRaiz);
    Testar21(vRaiz);
    TestarToken21(vRaiz);
    TestarModuloWeb(vRaiz);
    TestarLoginDaPonte(vRaiz);
    TestarEventosCliente(vRaiz);
    TestarDoisProjetos(vRaiz);
    TestarServidorCodigo(vRaiz);
    TestarExecucao(vRaiz);
    TestarRestUrl(vRaiz);
    TestarRestdw2ral(vRaiz);
    TestarCasca(vRaiz);
  finally
    // RALMIG_MANTER=1 keeps the folders, to look at what a failure left
    if GetEnvironmentVariable('RALMIG_MANTER') = '' then
      ApagarArvore(vRaiz);
  end;
  if GFalhas = 0 then
    WriteLn('tudo certo')
  else
    WriteLn(GFalhas, ' falha(s)');
  ExitCode := Ord(GFalhas > 0);
end.
