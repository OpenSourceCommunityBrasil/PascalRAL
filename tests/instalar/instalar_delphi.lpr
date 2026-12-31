program instalar_delphi;

{$mode ObjFPC}{$H+}

// Instala pacotes do RAL num Delphi da maquina — compila, escreve o registro
// e grava o recibo —, a mesma rodada que o instalador grafico faz.
//
//   instalar_delphi <raiz do RAL> [opcoes] [pacote ...]
//
//   --bds=23.0        qual Delphi (padrao: o mais novo achado)
//   --raiz-ide=<pasta> o Delphi desta pasta, achado ou nao pelo registro (uma
//                     copia: a troca do Indy, F23, mexe na pasta da IDE)
//   --ide-fechada     recusa com a IDE aberta, como o instalador
//   --so-runtime      sem registrar na IDE
//   --win64           tambem compila o runtime e poe o library path de Win64
//   --somente-paths   so library path e variavel, sem compilar nem instalar
//   --bpl=<pasta>     saida dos .bpl (padrao: a que a IDE usa)
//   --dcp=<pasta>     saida dos .dcp (padrao: a que a IDE usa)
//   --caminho=<p>     library path extra para compilar (mORMot2, Zeos...)
//   --chave-teste     trabalha numa COPIA do registro da IDE
//                     (HKCU\Software\RALInstaller-Teste\BDS\<ver>), sem tocar
//                     na IDE de verdade; a copia e refeita a cada rodada
//   --reusar-chave    como --chave-teste, mas usa a copia que ja esta la
//   --maquina-limpa=<pasta> um Delphi recem-instalado: a copia do registro perde
//                     os pacotes, as variaveis e os caminhos que nao sao da IDE,
//                     e a pasta faz as vezes da pasta publica dela (Bpl e Dcp),
//                     que comeca vazia. Com --reusar-chave, segue na mesma
//                     maquina da rodada anterior
//   --plano           so mostra o plano
//   --simular         monta tudo e diz o que escreveria, sem escrever
//   --reinstalar      compila e registra tudo, mesmo o que ja esta la
//   --manter          os pacotes do RAL que a IDE ja tem ficam (sem isso, o
//                     que nao foi pedido sai da IDE)
//   --recibos=<pasta> onde ficam os recibos (a comparacao com a IDE usa eles)
//   --desfazer=<recibo> volta o registro ao que era antes da rodada daquele
//                     recibo (os .bpl gravados ficam); dispensa a raiz
//
// <raiz do RAL> pode ser github:<versao> (ou github:estavel) com
// --pasta=<pasta de instalacao>: baixa a versao para <pasta>/PascalRAL/<versao>,
// com os submodulos dos pacotes pedidos, e instala dali — a mesma rodada da
// tela do instalador.
//
// Sem pacotes, instala PascalRALDsgn (e o que ele exige).
// Exemplo: instalar_delphi D:\...\PascalRAL-dev --bds=23.0 --chave-teste
//            --bpl=D:\temp\bpl --dcp=D:\temp\dcp IndyRAL

uses
  Classes, SysUtils, StrUtils, Registry, Windows,
  RALInst.IDE, RALInst.IDE.Delphi, RALInst.Catalogo, RALInst.Registro.Delphi,
  RALInst.Instalar.Delphi, RALInst.GitHub, RALInst.Zip, RALInst.Fontes,
  RALInst.Receitas, RALInst.Dependencias, RALInst.Compatibilidade, RALInst.Situacao;

type
  TSaida = class
  public
    procedure Linha(const ALinha: string);
  end;

procedure TSaida.Linha(const ALinha: string);
begin
  WriteLn(ALinha);
end;

procedure ApagarChave(const AChave: string);
var
  vReg: TRegistry;
  vSub: TStringList;
  vInt: integer;
begin
  vReg := TRegistry.Create(KEY_ALL_ACCESS);
  vSub := TStringList.Create;
  try
    vReg.RootKey := HKEY_CURRENT_USER;
    if not vReg.OpenKey(AChave, False) then
      Exit;
    vReg.GetKeyNames(vSub);
    vReg.CloseKey;
    for vInt := 0 to Pred(vSub.Count) do
      ApagarChave(AChave + '\' + vSub[vInt]);
    vReg.DeleteKey(AChave);
  finally
    vSub.Free;
    vReg.Free;
  end;
end;

/// The registry copy as a new Delphi has it: no package, variable or library
/// path entry of anyone but the IDE
procedure LimparChave(const AChave: string);
var
  vReg: TRegistry;
  vNomes, vPlataformas, vPartes: TStringList;
  vNome, vPlat, vValor, vNovo, vChave: string;
begin
  vReg := TRegistry.Create(KEY_ALL_ACCESS);
  vNomes := TStringList.Create;
  vPlataformas := TStringList.Create;
  vPartes := TStringList.Create;
  try
    vReg.RootKey := HKEY_CURRENT_USER;
    for vChave in TStringArray.Create('Known Packages', 'Known Packages x64',
                                      'Disabled Packages', 'Environment Variables',
                                      'Environment Variables x64') do
      if vReg.OpenKey(AChave + '\' + vChave, False) then
      begin
        vReg.GetValueNames(vNomes);
        for vNome in vNomes do
          if (Pos('$(BDS', UpperCase(vNome)) = 0) and
             not SameText(vNome, 'PATH') then
            vReg.DeleteValue(vNome);
        vReg.CloseKey;
      end;
    if not vReg.OpenKey(AChave + '\Library', False) then
      Exit;
    vReg.GetKeyNames(vPlataformas);
    vReg.CloseKey;
    vPartes.StrictDelimiter := True;
    vPartes.Delimiter := ';';
    for vPlat in vPlataformas do
      if vReg.OpenKey(AChave + '\Library\' + vPlat, False) then
      begin
        for vNome in TStringArray.Create('Search Path', 'Browsing Path') do
          if vReg.ValueExists(vNome) then
          begin
            vPartes.DelimitedText := vReg.ReadString(vNome);
            vNovo := '';
            for vValor in vPartes do
              if Pos('$(BDS', UpperCase(vValor)) = 1 then
                vNovo := vNovo + IfThen(vNovo <> '', ';', '') + vValor;
            vReg.WriteString(vNome, vNovo);
          end;
        vReg.CloseKey;
      end;
  finally
    vPartes.Free;
    vPlataformas.Free;
    vNomes.Free;
    vReg.Free;
  end;
end;

function BaixarVersao(const ARef, APasta: string; ANomes: TStrings; ASaida: TSaida): string;
var
  vRepo: TRepoGitHub;
  vVersoes: TVersoesRAL;
  vVersao: TVersaoRAL;
  vCat: TCatalogo;
  vLista: TList;
  vPreparo: TPreparoFontes;
  vZip: string;
  vInt, vSub: integer;
begin
  Result := '';
  if APasta = '' then
  begin
    WriteLn('github:<versao> precisa de --pasta=');
    Halt(2);
  end;
  vRepo := TRepoGitHub.Create(DonoRAL, RepoRAL);
  vVersoes := TVersoesRAL.Create(True);
  vCat := TCatalogo.Create;
  vLista := TList.Create;
  try
    if not vRepo.ListarVersoes(vVersoes) then
    begin
      WriteLn('ERRO: ', vRepo.Erro);
      Halt(1);
    end;
    if SameText(ARef, 'estavel') then
      vVersao := vVersoes.Recomendada
    else
      vVersao := vVersoes.Buscar(ARef);
    if vVersao = nil then
    begin
      WriteLn('ERRO: versão desconhecida: ', ARef);
      Halt(1);
    end;
    WriteLn('versão: ', vVersao.Descricao);
    // o catalogo do zip diz quais submodulos os pacotes pedidos usam
    if not vRepo.BaixarZip(vVersao.Ref, vVersao.Tipo = tvRamo, vZip) then
    begin
      WriteLn('ERRO: ', vRepo.Erro);
      Halt(1);
    end;
    vCat.Carregar(TOrigemZip.Create(vZip, 'PascalRAL ' + vVersao.Ref));
    vCat.Fechamento(tpDelphi, ANomes, vLista);

    vPreparo := TPreparoFontes.Create(vRepo, vVersao.Ref, vVersao.Tipo = tvRamo);
    try
      vPreparo.PastaBase := APasta;
      vPreparo.Log := @ASaida.Linha;
      for vInt := 0 to Pred(vLista.Count) do
        for vSub := 0 to Pred(TPacote(vLista[vInt]).Submodulos.Count) do
          vPreparo.Submodulos.Add(TPacote(vLista[vInt]).Submodulos[vSub]);
      if not vPreparo.Executar then
      begin
        WriteLn('ERRO: ', vPreparo.Erro);
        Halt(1);
      end;
      Result := vPreparo.PastaDestino;
    finally
      vPreparo.Free;
    end;
  finally
    vLista.Free;
    vCat.Free;
    vVersoes.Free;
    vRepo.Free;
  end;
end;

var
  GSaida: TSaida;
  GIDEs: TIDEList;
  GBusca: TBuscaDelphi;
  GCatalogo: TCatalogo;
  GInst: TInstalacaoDelphi;
  GIDE: TIDEInstance;
  GNomes, GExtras: TStringList;
  GRaiz, GBDS, GParam, GBpl, GDcp, GChaveTeste, GPasta: string;
  GWin64, GSomentePaths, GChave, GReusar, GPlano, GSimular, GOk: boolean;
  GReceitas: TReceitas;
  GReceita: TReceita;
  GExigidas: TStringList;
  GBaixa: TBaixaDependencia;
  GManifesto: TManifesto;
  GArqManifesto, GRaizIDE, GVersaoDep, GMotivoDep, GRecibos: string;
  GPastaReceitas, GPastaDeps, GLimpa: string;
  GIgnorar, GReinstalar, GManter, GFechada, GSoRuntime: boolean;
  vInt: integer;

begin
  SetConsoleOutputCP(CP_UTF8);
  // como o instalador (LCL) e o ralcli: sem isto, um zip com nomes chineses (CnPack)
  // nao extrai
  SetMultiByteConversionCodePage(CP_UTF8);
  SetMultiByteRTLFileSystemCodePage(CP_UTF8);
  if Copy(ParamStr(1), 1, 11) = '--desfazer=' then
  begin
    GSaida := TSaida.Create;
    WriteLn('desfazendo ', Copy(ParamStr(1), 12, MaxInt));
    if DesfazerRecibo(Copy(ParamStr(1), 12, MaxInt), @GSaida.Linha) then
      Halt(0)
    else
      Halt(1);
  end;

  if (ParamCount = 0) or (Copy(ParamStr(1), 1, 2) = '--') then
  begin
    WriteLn('uso: instalar_delphi <raiz do RAL> [--bds=23.0] [--win64] [--somente-paths] ',
            '[--bpl=pasta] [--dcp=pasta] [--caminho=pasta] [--chave-teste] [--plano] ',
            '[--simular] [pacote ...]');
    WriteLn('     instalar_delphi --desfazer=<recibo.json>');
    Halt(2);
  end;

  GRaiz := ParamStr(1);
  GNomes := TStringList.Create;
  GExtras := TStringList.Create;
  GWin64 := False;
  GSomentePaths := False;
  GChave := False;
  GReusar := False;
  GPlano := False;
  GSimular := False;

  for vInt := 2 to ParamCount do
  begin
    GParam := ParamStr(vInt);
    if Copy(GParam, 1, 6) = '--bds=' then
      GBDS := Copy(GParam, 7, MaxInt)
    else if Copy(GParam, 1, 11) = '--raiz-ide=' then
      GRaizIDE := Copy(GParam, 12, MaxInt)
    else if GParam = '--ide-fechada' then
      GFechada := True
    else if GParam = '--so-runtime' then
      GSoRuntime := True
    else if GParam = '--win64' then
      GWin64 := True
    else if GParam = '--somente-paths' then
      GSomentePaths := True
    else if Copy(GParam, 1, 8) = '--pasta=' then
      GPasta := Copy(GParam, 9, MaxInt)
    else if Copy(GParam, 1, 6) = '--bpl=' then
      GBpl := Copy(GParam, 7, MaxInt)
    else if Copy(GParam, 1, 6) = '--dcp=' then
      GDcp := Copy(GParam, 7, MaxInt)
    else if Copy(GParam, 1, 10) = '--caminho=' then
      GExtras.Add(Copy(GParam, 11, MaxInt))
    else if GParam = '--chave-teste' then
      GChave := True
    else if GParam = '--reusar-chave' then
    begin
      GChave := True;
      GReusar := True;
    end
    else if Copy(GParam, 1, 16) = '--maquina-limpa=' then
    begin
      GChave := True;
      GLimpa := IncludeTrailingPathDelimiter(Copy(GParam, 17, MaxInt));
    end
    else if GParam = '--plano' then
      GPlano := True
    else if Copy(GParam, 1, 11) = '--receitas=' then
      GPastaReceitas := Copy(GParam, 12, MaxInt)
    else if Copy(GParam, 1, 10) = '--recibos=' then
      GRecibos := Copy(GParam, 11, MaxInt)
    else if Copy(GParam, 1, 12) = '--manifesto=' then
      GArqManifesto := Copy(GParam, 13, MaxInt)
    else if Copy(GParam, 1, 7) = '--deps=' then
      GPastaDeps := Copy(GParam, 8, MaxInt)
    else if GParam = '--ignorar-existentes' then
      GIgnorar := True
    else if GParam = '--simular' then
      GSimular := True
    else if GParam = '--reinstalar' then
      GReinstalar := True
    else if GParam = '--manter' then
      GManter := True
    else if Copy(GParam, 1, 2) = '--' then
    begin
      WriteLn('opção desconhecida: ', GParam);
      Halt(2);
    end
    else
      GNomes.Add(GParam);
  end;
  if GNomes.Count = 0 then
    GNomes.Add('PascalRALDsgn');

  GSaida := TSaida.Create;
  GIDEs := TIDEList.Create(True);
  GBusca := TBuscaDelphi.Create;
  GCatalogo := TCatalogo.Create;
  GReceitas := TReceitas.Create;
  if GPastaReceitas = '' then
    GPastaReceitas := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\..\receitas');
  try
    GBusca.BuscarPadrao(GIDEs);
    GBusca.Finalizar(GIDEs);

    GIDE := nil;
    for vInt := 0 to Pred(GIDEs.Count) do
      if (GIDEs[vInt].Tipo = tiDelphi) and (GIDEs[vInt].RegKey <> '') and
         ((GBDS = '') or SameText(GIDEs[vInt].BDSVersao, GBDS)) then
      begin
        GIDE := GIDEs[vInt];
        Break;
      end;
    if GRaizIDE <> '' then
    begin
      GIDE := GBusca.InspecionarPasta(GRaizIDE);
      if GIDE <> nil then
        GIDEs.Add(GIDE);
    end;
    if GIDE = nil then
    begin
      WriteLn('Delphi registrado não encontrado', IfThen(GBDS <> '', ' para BDS ' + GBDS, ''));
      Halt(1);
    end;

    if GLimpa <> '' then
    begin
      ForceDirectories(GLimpa + 'Bpl');
      ForceDirectories(GLimpa + 'Dcp');
      GIDE.CommonDir := GLimpa;
    end;

    if SameText(Copy(GRaiz, 1, 7), 'github:') then
      GRaiz := BaixarVersao(Copy(GRaiz, 8, MaxInt), GPasta, GNomes, GSaida);

    if not GCatalogo.Carregar(GRaiz) then
    begin
      WriteLn('nenhum pacote em ', GRaiz);
      Halt(1);
    end;

    GInst := TInstalacaoDelphi.Create(GIDE, GCatalogo);
    try
      GInst.Pacotes.AddStrings(GNomes);
      if GWin64 then
        GInst.Plataformas.Add('win64');
      GInst.SomenteLibraryPath := GSomentePaths;
      GInst.SoRuntime := GSoRuntime;
      GInst.CaminhosExtras.AddStrings(GExtras);
      GInst.PastaBpl := GBpl;
      GInst.PastaDcp := GDcp;
      GInst.Simular := GSimular;
      GInst.Reinstalar := GReinstalar;
      GInst.ManterInstalados := GManter;
      GInst.Log := @GSaida.Linha;

      // F7: receitas e, com --deps=, o download do que a IDE nao tem
      GReceitas.CarregarPasta(GPastaReceitas);
      for vInt := 0 to Pred(GReceitas.Erros.Count) do
        WriteLn('ERRO: ', GReceitas.Erros[vInt]);
      GInst.Receitas := GReceitas;
      GInst.IgnorarExistentes := GIgnorar;

      // F6: o manifesto da versao do RAL; sem ele, o do repositorio do instalador
      GManifesto := TManifesto.Create;
      GManifesto.CarregarPadrao(GCatalogo.Origem);
      if GManifesto.Origem = '' then
      begin
        if GArqManifesto = '' then
          GArqManifesto := ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\..\manifesto\ral.json');
        GManifesto.CarregarArquivo(GArqManifesto);
      end;
      for vInt := 0 to Pred(GManifesto.Erros.Count) do
        WriteLn('ERRO: ', GManifesto.Erros[vInt]);
      WriteLn('manifesto: ', GManifesto.Origem);
      GInst.Manifesto := GManifesto;

      if GChave then
      begin
        GChaveTeste := '\Software\RALInstaller-Teste\BDS\' + GIDE.BDSVersao;
        if not GReusar then
          ApagarChave(GChaveTeste);
        if not GReusar and not CopiarChave(GIDE.RegKey, GChaveTeste) then
        begin
          WriteLn('não foi possível copiar HKCU', GIDE.RegKey, ' para HKCU', GChaveTeste);
          Halt(1);
        end;
        if (GLimpa <> '') and not GReusar then
          LimparChave(GChaveTeste);
        WriteLn('registro: cópia em HKCU', GChaveTeste, ' (a IDE não é tocada)');
        GInst.ChaveRegistro := GChaveTeste;
        GInst.ExigirIDEFechada := GFechada;
        GInst.PastaRecibos := GetTempDir + 'ralinstaller-teste-recibos';
      end;
      if GRecibos <> '' then
        GInst.PastaRecibos := GRecibos;

      if GPastaDeps <> '' then
      begin
        GExigidas := TStringList.Create;
        try
          GReceitas.Exigidas(GCatalogo, tpDelphi, GNomes, GExigidas);
          for vInt := 0 to Pred(GExigidas.Count) do
          begin
            GReceita := TReceita(GExigidas.Objects[vInt]);
            if not GReceita.PodeBaixar or not GReceita.Delphi.Existe or
               (not GIgnorar and (GInst.DependenciaInstalada(GReceita) <> '')) then
              Continue;
            // F6: a versao que esta IDE pede (manifesto, faixa da receita)
            GVersaoDep := GInst.VersaoDependencia(GReceita, GMotivoDep);
            if GMotivoDep <> '' then
            begin
              WriteLn('não baixa ', GReceita.Nome, ': ', GMotivoDep);
              Continue;
            end;
            GBaixa := TBaixaDependencia.Create(GReceita);
            try
              GBaixa.PastaBase := GPastaDeps;
              GBaixa.Log := @GSaida.Linha;
              GBaixa.VersaoPedida := GVersaoDep;
              if GPlano then
              begin
                // o plano so precisa saber para onde iria
                if GBaixa.ResolverVersao then
                  GInst.PastasDependencias.Values[ChaveDependencia(GReceita.Nome, GVersaoDep)] :=
                    GBaixa.PastaDestino;
              end
              else if GBaixa.Executar then
                GInst.PastasDependencias.Values[ChaveDependencia(GReceita.Nome, GVersaoDep)] :=
                  GBaixa.PastaDestino
              else
                WriteLn('ERRO: ', GBaixa.Erro);
            finally
              GBaixa.Free;
            end;
          end;
        finally
          GExigidas.Free;
        end;
      end;

      WriteLn(GInst.Plano);
      WriteLn('mudança (plano): ', GInst.TextoMudanca);
      if GPlano then
        Halt(0);

      GOk := GInst.Executar;
      WriteLn;
      WriteLn(GInst.Relatorio.Text);
      WriteLn(GInst.Falhas.Bloco);
      WriteLn('mudança: ', Ord(GInst.Mudanca), ' ', GInst.TextoMudanca);
      WriteLn('recibo: ', GInst.Recibo);
      if not GOk then
        Halt(1);
    finally
      GInst.Free;
    end;
  finally
    GCatalogo.Free;
    GBusca.Free;
    GIDEs.Free;
    GExtras.Free;
    GNomes.Free;
    GSaida.Free;
  end;
end.
