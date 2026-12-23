/// The link between the RAL server and the data modules of another framework:
/// `servidor-classe-ligar`. RDW is told the class of a data module
/// (`Pooler.ServerMethodClass := TDM`) and finds its events and database modules by
/// itself; RAL has to be given the routes and the modules. The class gets a class
/// method LigarAoServidor that does it and the assignment becomes a call to it, so
/// the project keeps working without a line written by hand.
unit RALMig.Acoes.Servidor;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, StrUtils,
  RALMig.Texto, RALMig.Tokens, RALMig.Regras, RALMig.Tipos, RALMig.Formulario, RALMig.&Uses;

type
  /// `servidor-classe-ligar`: `X.<propriedade> := TClass` and
  /// `X.<metodo>('context', TClass)` become `TClass.LigarAoServidor(X[, prefixes])`
  /// for a class of the project that got routes; what cannot be linked leaves the
  /// code with an item for the user
  TAcaoServidorClasseLigar = class(TAcaoMigracao)
  private
    FCtx: TContextoMigracao;
    /// Data module classes with something to link: name -> TModuloDados
    FModulos: TStringList;
    FRegra: TRegraMigracao;
    procedure ColetarModulos;
    procedure GerarLigacao;
    procedure LigarNoCodigo(AArq: TArquivoMigrado);
    procedure Pendentes;
    /// The class uses the global variable of its own type: one connection for every request
    procedure AvisarVariavelGlobal;
    /// The value of the context property of the server component ANome, a literal; ''
    function ContextoDe(AArq: TArquivoMigrado; const ANome: string): string;
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

implementation

uses
  RALMig.Acoes.Codigo, RALMig.Acoes.Formulario;

resourcestring
  SLigarFeito = '%s virou %s: as rotas dos eventos nascem no servidor e cada requisição usa um DataModule próprio, como no RDW';
  SLigarGerado = 'Método %s.LigarAoServidor criado: liga ao servidor RAL o que o DataModule publica';
  SLigarLogin = 'Os eventos de login de %s (OnUserBasicAuth, OnGetToken, OnUserTokenAuth) decidem quem entra, pela unit RALMigRDWAuth';
  SLigarContexto = 'As rotas respondem com e sem o contexto %s';
  SLigarFalta = 'Nada no código liga %s a um servidor RAL, então as rotas dele não existem.';
  SLigarFaltaFazer = 'Chame %s.LigarAoServidor(<servidor RAL>) antes de ativar o servidor.';
  SLigarSemRota = 'A atribuição %s saiu: %s não tem eventos nem módulos que o migrador tenha convertido em rotas.';
  SLigarSemRotaFazer = 'Crie no servidor RAL as rotas do que esse DataModule respondia.';

const
  CTiposCodigo = [taPas, taDpr, taLpr];

type
  TModuloDados = class
    Classe: string;
    Pas: TArquivoMigrado;
    /// Line of the root object, for the report
    Linha: integer;
    /// Names of the CriarRotas methods the class has
    Rotas: TStringList;
    /// The login events of the root object, as the arguments of RDWLogin
    Login: string;
    /// LigarAoServidor is already there (an earlier run)
    Tem: boolean;
    /// Something in the code calls it
    Ligado: boolean;
    constructor Create;
    destructor Destroy; override;
  end;

constructor TModuloDados.Create;
begin
  inherited Create;
  Rotas := TStringList.Create;
end;

destructor TModuloDados.Destroy;
begin
  Rotas.Free;
  inherited Destroy;
end;

{ TAcaoServidorClasseLigar }

procedure TAcaoServidorClasseLigar.ColetarModulos;
const
  CMarca = 'class procedure criarrotas';
  CLogin: array[0..2] of string = ('OnUserBasicAuth', 'OnGetToken', 'OnUserTokenAuth');
var
  vForms: TList;
  vInt, vPos, vFim, vFimDecl: integer;
  vArq, vPas: TArquivoMigrado;
  vFrm: TFormulario;
  vMod: TModuloDados;
  vBytes, vBaixo: string;
begin
  vForms := TList.Create;
  try
    FCtx.Conjunto.Listar([taForm], vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vPas := FCtx.Conjunto.UnidadeDe(vArq);
      if vPas = nil then
        Continue;
      vFrm := nil;
      try
        try
          vFrm := TFormulario.Create(vArq.Texto);
        except
          on EFormularioInvalido do
            Continue;
        end;
        if vFrm.RaizCount = 0 then
          Continue;
        vBytes := vPas.Texto.Bytes;
        vBaixo := LowerCase(vBytes);
        vFimDecl := FimDaDeclaracao(vBytes, vFrm.Raiz.Classe);
        if vFimDecl = 0 then
          Continue;
        vMod := TModuloDados.Create;
        vMod.Classe := vFrm.Raiz.Classe;
        vMod.Pas := vPas;
        vMod.Linha := vFrm.Raiz.LinhaInicio;
        vPos := PosEx(CMarca, vBaixo, 1);
        while (vPos > 0) and (vPos < vFimDecl) do
        begin
          vFim := PosEx('(', vBaixo, vPos);
          vMod.Rotas.Add(Copy(vBytes, vPos + Length('class procedure '), vFim - vPos - Length('class procedure ')));
          vPos := PosEx(CMarca, vBaixo, vPos + 1);
        end;
        vMod.Tem := Pos('class procedure ligaraoservidor(', Copy(vBaixo, 1, vFimDecl)) > 0;
        for vPos := 0 to High(CLogin) do
        begin
          if vPos > 0 then
            vMod.Login := vMod.Login + ', ';
          vMod.Login := vMod.Login + #39 + Trim(vFrm.Raiz.Valor(CLogin[vPos])) + #39;
        end;
        if vMod.Login = #39#39', '#39#39', '#39#39 then
          vMod.Login := '';
        if (vMod.Rotas.Count > 0) or (vMod.Login <> '') then
          FModulos.AddObject(vMod.Classe, vMod)
        else
          vMod.Free;
      finally
        vFrm.Free;
      end;
    end;
  finally
    vForms.Free;
  end;
end;

procedure TAcaoServidorClasseLigar.GerarLigacao;
var
  vInt, vK: integer;
  vMod: TModuloDados;
  vCorpo: string;
begin
  for vInt := 0 to FModulos.Count - 1 do
  begin
    vMod := TModuloDados(FModulos.Objects[vInt]);
    if vMod.Tem then
      Continue;
    vCorpo := 'class procedure ' + vMod.Classe +
      '.LigarAoServidor(AServidor: TRALServer; const APrefixos: string);' + #10 + 'begin' + #10;
    for vK := 0 to vMod.Rotas.Count - 1 do
      vCorpo := vCorpo + '  ' + vMod.Rotas[vK] + '(AServidor, APrefixos);' + #10;
    if vMod.Login <> '' then
      vCorpo := vCorpo + '  RDWLogin(AServidor, Self, ' + vMod.Login + ');' + #10;
    vCorpo := vCorpo + 'end;' + #10;
    if AcrescentarMetodo(vMod.Pas, vMod.Classe,
       'class procedure LigarAoServidor(AServidor: TRALServer; const APrefixos: string = ''/'');', vCorpo) then
      FCtx.Resultado.AdicionarFeito(FRegra.Id, vMod.Pas.Relativo, 1, Format(SLigarGerado, [vMod.Classe]));
    if vMod.Login <> '' then
    begin
      UsesUmaVez(vMod.Pas.Texto, 'RALServer', suInterface);
      // the class of AuthOptions, in the declaration of the events
      UsesUmaVez(vMod.Pas.Texto, 'RALMigRDWAuth', suInterface);
      GerarUnitDeApoio(FCtx, 'RALMigRDWAuth', vMod.Pas);
      FCtx.Resultado.AdicionarFeito(FRegra.Id, vMod.Pas.Relativo, 1, Format(SLigarLogin, [vMod.Classe]));
    end;
  end;
end;

function TAcaoServidorClasseLigar.ContextoDe(AArq: TArquivoMigrado; const ANome: string): string;
var
  vForm: TArquivoMigrado;
  vFrm: TFormulario;
  vObj: TNoFormulario;
begin
  Result := '';
  if FRegra.Param('contexto') = '' then
    Exit;
  vForm := FCtx.Conjunto.FormularioDe(AArq);
  if vForm = nil then
    Exit;
  vFrm := nil;
  try
    try
      vFrm := TFormulario.Create(vForm.Texto);
      vObj := vFrm.AcharObjeto(ANome);
      if vObj <> nil then
        Result := vObj.Valor(FRegra.Param('contexto'));
    except
      on EFormularioInvalido do
        Result := '';
    end;
  finally
    vFrm.Free;
  end;
  // a plain literal only
  if (Length(Result) < 3) or (Result[1] <> #39) or (Pos(#39, Copy(Result, 2, Length(Result) - 2)) > 0) then
    Result := '';
end;

procedure TAcaoServidorClasseLigar.LigarNoCodigo(AArq: TArquivoMigrado);
var
  vAn: TAnalise;
  i, vIni, vFim, vExpr, vInd, vAbre, vVirg, vPv, vAte: integer;
  vClasse, vServidor, vNome, vContexto, vPrefixos, vNovo, vOriginal: string;
  vMod: TModuloDados;
  vRota, vSozinho: boolean;
begin
  vAn := NovaAnalise(AArq, FCtx);
  try
    i := 0;
    while (i >= 0) and (i < vAn.Toks.Count) do
    begin
      vExpr := -1;
      vRota := False;
      vPrefixos := '';
      if vAn.EhId(i) and (vAn.Toks.Anterior(i) >= 0) and vAn.EhSimb(vAn.Toks.Anterior(i), '.') and
         (vAn.Toks.Proximo(i) >= 0) and not DentroDeDesativado(AArq, vAn.Toks[i].Inicio) then
      begin
        if vAn.IdIs(i, FRegra.Param('propriedade')) and vAn.EhSimb(vAn.Toks.Proximo(i), ':=') then
          vExpr := vAn.Toks.Proximo(vAn.Toks.Proximo(i))
        else if (FRegra.Param('metodo') <> '') and vAn.IdIs(i, FRegra.Param('metodo')) and
                vAn.EhSimb(vAn.Toks.Proximo(i), '(') then
        begin
          // X.AddDataRoute('context', TClass): the context is part of the route
          vAbre := vAn.Toks.Proximo(i);
          vVirg := vAn.Toks.Proximo(vAn.Toks.Proximo(vAbre));
          if vAn.EhSimb(vVirg, ',') then
          begin
            vPrefixos := vAn.Fatia(vAn.Toks.Proximo(vAbre), vAn.Toks.Proximo(vAbre));
            if (Length(vPrefixos) > 2) and (vPrefixos[1] = #39) then
            begin
              vExpr := vAn.Toks.Proximo(vVirg);
              vRota := True;
              vPrefixos := #39 + '/' + Copy(vPrefixos, 2, MaxInt);
            end;
          end;
        end;
      end;
      if vExpr >= 0 then
      begin
        vIni := vAn.InicioDesignador(i);
        vFim := vAn.FimDoComando(i);
        // the class: an identifier, maybe with the unit in front
        vClasse := '';
        if vRota then
          vAte := vAn.Toks.Anterior(vAn.Fecha(vAn.Toks.Proximo(i)))
        else
          vAte := vFim;
        if vAn.EhId(vAte) and ((vAte = vExpr) or (vAn.EhId(vExpr) and vAn.EhSimb(vAn.Toks.Proximo(vExpr), '.') and
           (vAn.Toks.Proximo(vAn.Toks.Proximo(vExpr)) = vAte))) then
          vClasse := vAn.N(vAte);
        vInd := -1;
        if vClasse <> '' then
          vInd := FModulos.IndexOf(vClasse);
        if (vIni >= 0) and (vInd >= 0) then
        begin
          vMod := TModuloDados(FModulos.Objects[vInd]);
          vMod.Ligado := True;
          vServidor := vAn.Fatia(vIni, vAn.Toks.Anterior(vAn.Toks.Anterior(i)));
          vNome := vAn.N(vAn.Toks.Anterior(vAn.Toks.Anterior(i)));
          vOriginal := vAn.Fatia(vIni, vFim);
          vContexto := '';
          if not vRota then
          begin
            vContexto := ContextoDe(AArq, vNome);
            if vContexto <> '' then
              vPrefixos := #39 + '/,/' + Copy(vContexto, 2, MaxInt);
          end;
          vNovo := vAn.Fatia(vExpr, vAte) + '.LigarAoServidor(' + vServidor;
          if vPrefixos <> '' then
            vNovo := vNovo + ', ' + vPrefixos;
          vNovo := vNovo + ')';
          AArq.Texto.AdicionarEdicao(vAn.Toks[vIni].Inicio, vAn.Toks[vFim].Fim - vAn.Toks[vIni].Inicio, vNovo);
          AddFeito(FCtx, FRegra, vAn, i, Format(SLigarFeito, [vOriginal, vNovo]));
          if vContexto <> '' then
            AddFeito(FCtx, FRegra, vAn, i, Format(SLigarContexto, [vContexto]));
        end
        else if vIni >= 0 then
        begin
          // nothing of that class became a route: the statement leaves, with a note
          vPv := vAn.Toks.Proximo(vFim);
          vAte := vFim;
          vSozinho := (vAn.Toks.Anterior(vIni) >= 0) and (vAn.EhSimb(vAn.Toks.Anterior(vIni), ';') or
            vAn.EhPal(vAn.Toks.Anterior(vIni), 'begin') or vAn.EhPal(vAn.Toks.Anterior(vIni), 'try'));
          if (vPv >= 0) and vAn.EhSimb(vPv, ';') and vSozinho then
            vAte := vPv;
          vOriginal := vAn.Fatia(vIni, vFim);
          vNovo := '';
          if not vSozinho then
            vNovo := 'begin end';
          if not SameText(vClasse, 'nil') then
            FCtx.Resultado.AdicionarManual(FRegra.Id, AArq.Relativo, vAn.Linha(i),
              Format(SLigarSemRota, [vOriginal, vAn.Fatia(vExpr, vExpr)]), SLigarSemRotaFazer, vOriginal, FRegra.Wiki);
          AArq.Texto.AdicionarEdicao(vAn.Toks[vIni].Inicio, vAn.Toks[vAte].Fim - vAn.Toks[vIni].Inicio, vNovo);
        end;
        i := vFim;
      end
      // a call an earlier run (or the user) wrote
      else if vAn.EhId(i) and vAn.IdIs(i, 'LigarAoServidor') and vAn.EhSimb(vAn.Toks.Anterior(i), '.') then
      begin
        vInd := FModulos.IndexOf(vAn.N(vAn.Toks.Anterior(vAn.Toks.Anterior(i))));
        // not the header of the method itself
        if (vInd >= 0) and not vAn.EhPal(vAn.Toks.Anterior(vAn.Toks.Anterior(vAn.Toks.Anterior(i))), 'procedure') then
          TModuloDados(FModulos.Objects[vInd]).Ligado := True;
      end;
      i := vAn.Toks.Proximo(i);
    end;
  finally
    vAn.Free;
  end;
end;

procedure TAcaoServidorClasseLigar.Pendentes;
var
  vInt: integer;
  vMod: TModuloDados;
begin
  for vInt := 0 to FModulos.Count - 1 do
  begin
    vMod := TModuloDados(FModulos.Objects[vInt]);
    if not vMod.Ligado then
      FCtx.Resultado.AdicionarManual(FRegra.Id, vMod.Pas.Relativo, 1, Format(SLigarFalta, [vMod.Classe]),
        Format(SLigarFaltaFazer, [vMod.Classe]), '', FRegra.Wiki);
  end;
end;

procedure TAcaoServidorClasseLigar.AvisarVariavelGlobal;
var
  vInt, i, vPt: integer;
  vMod: TModuloDados;
  vAn: TAnalise;
  vVar, vTxt: string;
begin
  for vInt := 0 to FModulos.Count - 1 do
  begin
    vMod := TModuloDados(FModulos.Objects[vInt]);
    vAn := NovaAnalise(vMod.Pas, FCtx);
    try
      // `Name: TClass;` in the var section of the interface
      vVar := '';
      i := 0;
      while (vVar = '') and (i < vAn.Toks.Count) and (i < vAn.ImplTok) do
      begin
        if vAn.IdIs(i, vMod.Classe) then
        begin
          vPt := vAn.Toks.Anterior(i);
          if (vPt > 0) and vAn.EhSimb(vPt, ':') and vAn.EhPal(vAn.Toks.Anterior(vAn.Toks.Anterior(vPt)), 'var') then
            vVar := vAn.N(vAn.Toks.Anterior(vPt));
        end;
        i := vAn.Toks.Proximo(i);
      end;
      if vVar = '' then
        Continue;
      i := vAn.ImplTok;
      while i < vAn.Toks.Count do
      begin
        if vAn.IdIs(i, vVar) and vAn.EhSimb(vAn.Toks.Proximo(i), '.') and
           not vAn.EhSimb(vAn.Toks.Anterior(i), '.') and not DentroDeDesativado(vMod.Pas, vAn.Toks[i].Inicio) then
        begin
          vTxt := TextoRegra(FRegra, 'comportamento', FCtx,
            ['classe', vMod.Classe, 'nome', vVar, 'arquivo', vMod.Pas.Relativo, 'linha', IntToStr(vAn.Linha(i))]);
          if vTxt <> '' then
            FCtx.Resultado.AdicionarComportamento(FRegra.Id, RotuloDoPasso(FCtx), vTxt, '', FRegra.Wiki,
              FRegra.Topico);
          Break;
        end;
        i := vAn.Toks.Proximo(i);
      end;
    finally
      vAn.Free;
    end;
  end;
end;

function TAcaoServidorClasseLigar.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vInt: integer;
begin
  Result := True;
  FRegra := ARegra;
  FCtx := AContexto;
  FModulos := TStringList.Create;
  vArqs := TList.Create;
  try
    FModulos.OwnsObjects := True;
    ColetarModulos;
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra) * CTiposCodigo, vArqs);
    for vInt := 0 to vArqs.Count - 1 do
      LigarNoCodigo(TArquivoMigrado(vArqs[vInt]));
    AvisarVariavelGlobal;
    GerarLigacao;
    Pendentes;
  finally
    vArqs.Free;
    FreeAndNil(FModulos);
  end;
end;

initialization
  RegistrarAcao(arServidorClasseLigar, TAcaoServidorClasseLigar);

end.
