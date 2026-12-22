program modulos;

{$mode ObjFPC}{$H+}

// Modulos do migrador e a deteccao do RDW (MM1 e R1).
//   modulos --testes              casos sinteticos (pasta temporaria)
//   modulos --corpus <pasta>...   detecta pastas de projetos reais (so leitura)
//
// Compilar (da raiz do migrador):
//   fpc -B -MObjFPC -Sh -Fusrc/classes -FUlib/testes -FElib/testes tests/modulos/modulos.lpr

uses
  Classes, SysUtils, FileUtil,
  RALMig.Tipos, RALMig.Projeto, RALMig.Modulos, RALMig.Modulo.RDW;

var
  GFalhas: integer = 0;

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
  vRaiz := IncludeTrailingPathDelimiter(GetTempDir) + 'ralmig-modulos-' + IntToStr(GetProcessID) + PathDelim;
  try
    TestarSintetico(vRaiz);
  finally
    DeleteDirectory(vRaiz, False);
  end;
  if GFalhas = 0 then
    WriteLn('tudo certo')
  else
    WriteLn(GFalhas, ' falha(s)');
  ExitCode := Ord(GFalhas > 0);
end.
