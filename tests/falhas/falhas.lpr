program falhas;

{$mode ObjFPC}{$H+}

// O analisador de falhas (RALInst.Falhas): um pedaco real do log de uma
// instalacao que falhou (log-real.txt: o erro de compilacao do SynopseRAL e o
// link da IDE com o custapache24 do WebBrokerRAL) vira o bloco
// FALHA / CAUSA / O QUE FAZER, o culpado do link e mapeado para o pacote do
// catalogo e as linhas de ruido (hints, notes) sao reconhecidas.
//
//   falhas [<raiz do RAL 2.0>]      rode da raiz do instalador; padrao: ../PascalRAL-2.0
//                                   (sem ela, so o que nao precisa do catalogo)

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, RALInst.Catalogo, RALInst.Falhas;

var
  GFalhas: integer = 0;

procedure Conferir(ACondicao: boolean; const ATexto: string);
begin
  if ACondicao then
    WriteLn('  ok    ', ATexto)
  else
  begin
    WriteLn('  FALHA ', ATexto);
    Inc(GFalhas);
  end;
end;

function Tem(const ATexto, AParte: string): boolean;
begin
  Result := Pos(AParte, ATexto) > 0;
end;

var
  GPasta, GRaiz, GBloco: string;
  GTudo, GCompila, GLink, GLinhas, GPacotes, GUnidades, GSimbolos: TStringList;
  GCat: TCatalogo;
  GInt, GVez: integer;
  GFa: TFalhas;
begin
  GPasta := ExtractFilePath(ParamStr(0));
  if ParamCount > 0 then
    GRaiz := ParamStr(1)
  else
    GRaiz := ExpandFileName('../PascalRAL-2.0');
  GTudo := TStringList.Create;
  GCompila := TStringList.Create;
  GLink := TStringList.Create;
  GLinhas := TStringList.Create;
  GPacotes := TStringList.Create;
  GUnidades := TStringList.Create;
  GSimbolos := TStringList.Create;
  GFa := TFalhas.Create;
  GCat := nil;
  try
    // o fixture fica ao lado do fonte do teste
    if FileExists(GPasta + 'log-real.txt') then
      GTudo.LoadFromFile(GPasta + 'log-real.txt')
    else
      GTudo.LoadFromFile('tests' + PathDelim + 'falhas' + PathDelim + 'log-real.txt');
    for GInt := 0 to Pred(GTudo.Count) do
      if GTudo[GInt] = '----' then
        Break
      else
        GCompila.Add(GTudo[GInt]);
    for GInt := GCompila.Count + 1 to Pred(GTudo.Count) do
      GLink.Add(GTudo[GInt]);

    WriteLn('Erro de compilacao (SynopseRAL)');
    Conferir(PrimeiroErroCompilador(GCompila) =
      'RALSynopseServer.pas(518,13): (5000) Identifier not found "fInternalFlags"',
      'primeira linha de erro: arquivo(l,c) e a mensagem');
    Conferir(not FalhaDeLink(GCompila), 'o erro de compilacao nao e de link');
    GFa.AdicionarCompilacao('SynopseRAL', GCompila, 'mORMot2 master 18b2c46');
    GBloco := GFa.Bloco;
    WriteLn(GBloco);
    Conferir(Tem(GBloco, 'FALHA: SynopseRAL ficou de fora'), 'o bloco diz o que falhou');
    Conferir(Tem(GBloco, 'CAUSA:') and Tem(GBloco, 'O QUE FAZER:'), 'tem CAUSA e O QUE FAZER');
    Conferir(Tem(GBloco, 'mORMot2 master 18b2c46') and Tem(GBloco, 'incompat'),
      'aponta a versao da dependencia como incompativel');
    Conferir(Tem(GBloco, 'fInternalFlags'), 'traz a linha do erro');
    GFa.Limpar;
    GFa.AdicionarCompilacao('SynopseRAL', GCompila, '');
    Conferir(not Tem(GFa.Bloco, 'incompat'), 'sem dependencia baixada nao acusa a dependencia');

    WriteLn('Link da IDE');
    Conferir(FalhaDeLink(GLink), 'e uma falha de link');
    Conferir(ReferenciasIndefinidas(GLink, GLinhas) >= 20, 'acha as referencias indefinidas (' +
      IntToStr(GLinhas.Count) + ')');
    // sem catalogo: so as units
    CulpadosDoLink(GLink, nil, GPacotes, GUnidades, GSimbolos);
    Conferir(GPacotes.Count = 0, 'sem catalogo nao ha pacote');
    Conferir((GUnidades.IndexOf('custapache24') >= 0) and (GUnidades.IndexOf('httpd24') >= 0),
      'as units culpadas: custapache24 e httpd24');
    Conferir((GSimbolos.IndexOf('ap_rwrite') >= 0) and (GSimbolos.IndexOf('apr_table_get') >= 0),
      'os simbolos que faltam');

    if DirectoryExists(GRaiz) then
    begin
      GCat := TCatalogo.Create;
      Conferir(GCat.Carregar(GRaiz), 'carrega o catalogo de ' + GRaiz);
      GPacotes.Clear;
      GUnidades.Clear;
      GSimbolos.Clear;
      CulpadosDoLink(GLink, GCat, GPacotes, GUnidades, GSimbolos);
      Conferir((GPacotes.Count = 1) and (GPacotes[0] = 'WebBrokerRAL'),
        'o culpado e o pacote WebBrokerRAL (achou: ' + GPacotes.CommaText + ')');
      Conferir(GUnidades.IndexOf('custapache24') >= 0, 'e as units do FPC ficam a parte');
    end
    else
      WriteLn('  --    sem a arvore do RAL 2.0 em ', GRaiz, ': mapeamento unit -> pacote pulado');

    GFa.Limpar;
    GPacotes.Clear;
    GPacotes.Add('WebBrokerRAL');
    GFa.AdicionarLink(GLink, GPacotes, GUnidades, True);
    GBloco := GFa.Bloco;
    WriteLn(GBloco);
    Conferir(Tem(GBloco, 'FALHA: a reconstru'), 'o bloco fala da reconstrucao da IDE');
    Conferir(Tem(GBloco, 'ap_'), 'cita os simbolos');
    Conferir(Tem(GBloco, 'WebBrokerRAL'), 'cita o pacote que ficou so registrado');
    Conferir(Tem(GBloco, 'custapache24'), 'cita a unit');

    WriteLn('Biblioteca estatica que nao liga (Brotli no FPC 3.3.1)');
    for GVez := 0 to 1 do
    begin
      GLink.Clear;
      if GVez = 0 then
        GLink.Add('C:\laz\ide\lazarus.pp(182,1) Error: Can''t open object file: libbrotli.a')
      else
        GLink.Add('C:\laz\ide\lazarus.pp(182,1) Error: (9221) Undefined symbol: ' +
          '__imp_BrotliDefaultAllocFunc (first seen in libbrotli.a(memory.o))');
      Conferir(FalhaDeLink(GLink), 'e uma falha de link');
      BibliotecasDoLink(GLink, GLinhas);
      Conferir(GLinhas.CommaText = 'libbrotli.a', 'a biblioteca: ' + GLinhas.CommaText);
      GPacotes.Clear;
      if GCat <> nil then
      begin
        CulpadosDoLink(GLink, GCat, GPacotes, GUnidades, GSimbolos);
        Conferir(GPacotes.CommaText = 'RALCompressBrotliPackage',
          'o pacote que a pede: ' + GPacotes.CommaText);
      end
      else
        GPacotes.Add('RALCompressBrotliPackage');
      GUnidades.Clear;
      GFa.Limpar;
      GFa.AdicionarLink(GLink, GPacotes, GUnidades, True);
      GBloco := GFa.Bloco;
      WriteLn(GBloco);
      Conferir(Tem(GBloco, 'biblioteca libbrotli.a') and
        Tem(GBloco, 'RALCompressBrotliPackage'), 'o bloco diz a biblioteca e o pacote');
    end;

    WriteLn('Ruido do log');
    Conferir(LinhaRuido('/x/a.pas(13,3) Hint: (5023) Unit "A" not used in b'), 'Hint do compilador');
    Conferir(LinhaRuido('/x/fgl.pp(1031,7) Note: (6058) Call to subroutine'), 'Note do compilador');
    Conferir(LinhaRuido('Hint: (11030) Start of reading config file /x/fpc.cfg'), 'Hint sem arquivo');
    Conferir(LinhaRuido('Hint: (lazbuild) Registering package link "/x/indylaz.lpk"'),
      'Registering package link do lazbuild');
    Conferir(LinhaRuido('Info: (lazarus) Param[3]="-Fu/x"'), 'Info do lazarus');
    Conferir(LinhaRuido('(3104) Compiling ide/lazarus.pp'), 'andamento numerado do compilador');
    Conferir(LinhaRuido('600 7.632/9.184 Kb Used'), 'contador de memoria');
    Conferir(not LinhaRuido('/x/RALSynopseServer.pas(518,13) Error: (5000) Identifier not found "a"'),
      'Error nunca e ruido');
    Conferir(not LinhaRuido('Fatal: (1018) Compilation aborted'), 'Fatal nunca e ruido');
    Conferir(not LinhaRuido('/x/lazarus.pp(182,1) Error: (9013) Error while linking'), 'Error while linking');
    Conferir(not LinhaRuido('ERRO: lazbuild terminou com código 512'), 'linha do instalador');
    Conferir(not LinhaRuido('/x/ral/src/RALStream.pas(548,40) Warning: (5066) Symbol "Time" is deprecated'),
      'Warning do RAL fica');
    AcrescentarRaizDeRuido('/ide/lazarus');
    Conferir(LinhaRuido('/ide/lazarus/components/a.inc(441,24) Warning: (5044) Symbol "faSysFile" is not portable'),
      'Warning das fontes da IDE some');
    Conferir(not LinhaRuido('/ide/lazarus2/a.pas(1,1) Warning: (5044) x'), 'so a pasta da IDE, nao a vizinha');
    // o log de verdade: quanto sobra para a tela
    GInt := 0;
    for GBloco in GTudo do
      if not LinhaRuido(GBloco) then
        Inc(GInt);
    Conferir(GInt < GTudo.Count, 'do trecho real, ' + IntToStr(GTudo.Count - GInt) + ' de ' +
      IntToStr(GTudo.Count) + ' linhas vao so para o arquivo');
  finally
    GCat.Free;
    GFa.Free;
    GSimbolos.Free;
    GUnidades.Free;
    GPacotes.Free;
    GLinhas.Free;
    GLink.Free;
    GCompila.Free;
    GTudo.Free;
  end;
  WriteLn;
  if GFalhas = 0 then
    WriteLn('todos os testes passaram')
  else
  begin
    WriteLn(GFalhas, ' falha(s)');
    Halt(1);
  end;
end.
