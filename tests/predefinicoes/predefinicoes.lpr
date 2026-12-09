program predefinicoes;

{$mode ObjFPC}{$H+}

// Predefinicoes da tela de recursos, sem GUI.
//   predefinicoes <raiz do instalador> <raiz do RAL 2.0>
// Le manifesto/predefinicoes.json e confere, contra o catalogo real do RAL, que
// cada predefinicao acha seus pacotes (Lazarus e Delphi), que a que nao tem
// nada na versao some e que um arquivo ao lado do exe substitui por id.

uses
  Classes, SysUtils, RALInst.Catalogo, RALInst.Predefinicoes, RALInst.Traducao;

var
  GFalhas: integer = 0;

procedure Conferir(ACond: boolean; const ATexto: string);
begin
  if ACond then
    WriteLn('ok   ', ATexto)
  else
  begin
    WriteLn('FALHA ', ATexto);
    Inc(GFalhas);
  end;
end;

function Ler(const AArquivo: string): string;
var
  vLista: TStringList;
begin
  vLista := TStringList.Create;
  try
    vLista.LoadFromFile(AArquivo);
    Result := vLista.Text;
  finally
    vLista.Free;
  end;
end;

// o TextoPO procura em <exe>/languages
procedure CopiarPO(const ARaiz, AIdioma: string);
var
  vLista: TStringList;
begin
  ForceDirectories(ExtractFilePath(ParamStr(0)) + 'languages');
  vLista := TStringList.Create;
  try
    vLista.LoadFromFile(IncludeTrailingPathDelimiter(ARaiz) + 'src' + PathDelim +
      'languages' + PathDelim + 'ralinstaller.' + AIdioma + '.po');
    vLista.SaveToFile(ExtractFilePath(ParamStr(0)) + 'languages' + PathDelim +
      'ralinstaller.' + AIdioma + '.po');
  finally
    vLista.Free;
  end;
end;

var
  vPre: TPredefinicoes;
  vRal: TCatalogo;
  vNomes, vAusentes: TStringList;
  vInt: integer;
  vTipo: TTipoPacote;
  vVazio: TCatalogo;
begin
  if ParamCount < 2 then
  begin
    WriteLn('uso: predefinicoes <raiz do instalador> <raiz do RAL 2.0>');
    Halt(2);
  end;
  // como na GUI (LCL): textos em UTF-8
  SetMultiByteConversionCodePage(CP_UTF8);
  SetMultiByteRTLFileSystemCodePage(CP_UTF8);
  DefaultSystemCodePage := CP_UTF8;
  CopiarPO(ParamStr(1), 'en-US');
  CopiarPO(ParamStr(1), 'es-ES');
  vPre := TPredefinicoes.Create;
  vNomes := TStringList.Create;
  vAusentes := TStringList.Create;
  try
    Conferir(vPre.CarregarTexto(Ler(IncludeTrailingPathDelimiter(ParamStr(1)) +
      'manifesto' + PathDelim + 'predefinicoes.json')), 'JSON embutido le');
    Conferir(vPre.Count = 9, 'nove predefinicoes (veio ' + IntToStr(vPre.Count) + ')');
    Conferir(not vPre.CarregarTexto('{ isto nao e json'), 'JSON ruim recusado');
    Conferir(vPre.Buscar('web') <> nil, 'web existe');
    Conferir(vPre.Buscar('dbware') <> nil, 'dbware existe');
    Conferir(vPre.Buscar('rest') <> nil, 'rest existe');


    vRal := TCatalogo.Create;
    try
      Conferir(vRal.Carregar(ParamStr(2)), 'catalogo do RAL carrega');
      for vTipo in [tpLazarus, tpDelphi] do
      begin
        WriteLn('-- ', NomeTipoPacote(vTipo));
        for vInt := 0 to Pred(vPre.Count) do
        begin
          vNomes.Clear;
          vAusentes.Clear;

          vPre.Resolver(vPre[vInt], vRal, [vTipo], vNomes, vAusentes);
          WriteLn('   ', vPre[vInt].Id, ': ', vNomes.CommaText);
          Conferir(vAusentes.Count = 0, NomeTipoPacote(vTipo) + ' ' + vPre[vInt].Id +
            ' sem pacote ausente ' + vAusentes.CommaText);
          Conferir(vPre.Aplicavel(vPre[vInt], vRal, [vTipo]),
            NomeTipoPacote(vTipo) + ' ' + vPre[vInt].Id + ' aplicavel');
          if not vPre[vInt].Todos then
            Conferir(vNomes.IndexOf('PascalRAL') >= 0,
              vPre[vInt].Id + ' leva o nucleo');
        end;
      end;
      // o DAC nativo: SQLdb no Lazarus, FireDAC no Delphi
      vNomes.Clear;
      vPre.Resolver(vPre.Buscar('dbware'), vRal, [tpLazarus], vNomes, nil);
      Conferir(vNomes.IndexOf('raldbsqldbpackage') >= 0, 'dbware Lazarus = SQLdb');
      Conferir(vNomes.IndexOf('RALDBFireDACPackage') < 0, 'dbware Lazarus sem FireDAC');
      vNomes.Clear;
      vPre.Resolver(vPre.Buscar('dbware'), vRal, [tpDelphi], vNomes, nil);
      Conferir(vNomes.IndexOf('RALDBFireDACPackage') >= 0, 'dbware Delphi = FireDAC');
      Conferir(vNomes.IndexOf('raldbsqldbpackage') < 0, 'dbware Delphi sem SQLdb');
      // as duas IDEs juntas: cada uma com o seu
      vNomes.Clear;
      vPre.Resolver(vPre.Buscar('dbware'), vRal, [tpLazarus, tpDelphi], vNomes, nil);
      Conferir((vNomes.IndexOf('raldbsqldbpackage') >= 0) and
               (vNomes.IndexOf('RALDBFireDACPackage') >= 0), 'dbware nas duas IDEs');
      // idioma
      TraduzirMensagens('en-US');
      Conferir(IdiomaAtual = 'en-US', 'idioma en-US aplicado');
      Conferir(Pos('Minimum', vPre.Buscar('web').Descricao) > 0, 'descricao en-US');
      TraduzirMensagens('es-ES');
      Conferir(Pos('mínimos', vPre.Buscar('web').Descricao) > 0, 'descricao es-ES');
      TraduzirMensagens('pt-BR');
      Conferir(Pos('Recursos mínimos', vPre.Buscar('rest').Descricao) > 0,
        'descricao pt-BR');
    finally
      vRal.Free;
    end;
    // catalogo vazio: nada aplicavel, so predefinicoes sem recursos nao somem
    // por engano
    vVazio := TCatalogo.Create;
    try
      Conferir(not vPre.Aplicavel(vPre.Buscar('web'), vVazio, [tpLazarus]),
        'catalogo vazio: web some');
      Conferir(not vPre.Aplicavel(vPre.Buscar('minimo'), vVazio, [tpLazarus]),
        'catalogo vazio: minimo some');
      Conferir(not vPre.Aplicavel(vPre.Buscar('completo'), vVazio, [tpLazarus]),
        'catalogo vazio: completo some');
    finally
      vVazio.Free;
    end;
    // arquivo do usuario: mesmo id substitui, id novo entra
    Conferir(vPre.CarregarTexto('{"predefinicoes":[{"id":"web","nome":{"pt-BR":"Minha"},' +
      '"recursos":["IndyRAL"]},{"id":"nova","nome":{"pt-BR":"Nova"},"recursos":[]}]}'),
      'texto do usuario le');
    Conferir(vPre.Count = 10, 'id novo entra (' + IntToStr(vPre.Count) + ')');
    Conferir(vPre.Buscar('web').Nome = 'Minha', 'mesmo id substitui');
    Conferir(vPre.Buscar('web').TotalRecursos = 1, 'recursos do substituto');
  finally
    vAusentes.Free;
    vNomes.Free;
    vPre.Free;
  end;
  WriteLn;
  if GFalhas = 0 then
    WriteLn('PREDEFINICOES: OK')
  else
    WriteLn('PREDEFINICOES: ', GFalhas, ' falha(s)');
  Halt(Ord(GFalhas > 0));
end.
