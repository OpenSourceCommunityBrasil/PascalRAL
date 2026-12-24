/// The database access of the server data modules of another framework:
/// `banco-servidor-ligar`. In RDW a pooler and a driver on the data module let the
/// remote datasets reach the connection of that same data module; in RAL that is a
/// module of the server. The pooler and the driver leave the form and the class gets
/// a class method CriarRotas<Pooler> that creates the module on the server with the
/// support unit RALMigRDWDatabase, which goes on taking the settings from the
/// connection of the project. What it cannot convert is left to the class rules.
unit RALMig.Acoes.Banco;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, StrUtils,
  RALMig.Texto, RALMig.Tokens, RALMig.Regras, RALMig.Tipos, RALMig.Formulario, RALMig.&Uses,
  RALMig.Acoes.Formulario;

type
  /// `banco-servidor-ligar`: params `poolers` (classes), `drivers` (driver class ->
  /// RAL driver: FireDAC, Zeos or SQLDB; the native driver of RDW 2.1 goes by the class
  /// of its NativeLink, which is the one that knows the connection)
  TAcaoBancoServidorLigar = class(TAcaoFormBase)
  private
    /// The object ANome ('Name' or 'Form.Name') of the project, looking first in AFrm;
    /// AOnde gets the name of the form when it is another one
    function Achar(AFrm: TFormulario; const ANome: string; out AOnde: string): TNoFormulario;
    /// The driver of the pooler AObj and, for the native driver, the link it works with
    /// (ALink, nil for the others); AOnde as in Achar, for the one with the connection
    function AcharDriver(AFrm: TFormulario; AObj: TNoFormulario; out ALink: TNoFormulario;
      out AOnde: string): TNoFormulario;
    /// The uses of `Pooler.Active` in the code go to the support unit; False when the
    /// code uses the pooler in another way (nothing is written then)
    function CodigoDoPooler(APas: TArquivoMigrado; const ANome: string; AFazer: boolean): boolean;
    function Converter(AArq: TArquivoMigrado; AFrm: TFormulario; AObj: TNoFormulario): boolean;
  protected
    procedure Executar; override;
  end;

implementation

uses
  RALMig.Acoes.Codigo;

resourcestring
  SBancoFeito = '%s e %s viraram um módulo de banco no servidor RAL, em /%s, criado em %s: a conexão continua a ser %s, com o BeforeConnect dela';
  SBancoCodigo = '%s agora é %s: a unit RALMigRDWDatabase, criada no seu projeto, liga e desliga o acesso ao banco';
  SBancoSQL = 'O servidor migrado recusa (HTTP 403) o SQL que os clientes mandam para %s: no RAL o AllowAnySQL e as stored procedures vêm desligados, e no RDW qualquer comando rodava.';
  SBancoSQLFazer = 'Em %s.%s, passe a RALMigRDWDatabaseLink, depois de APrefixos, um OnValidateSQL que aceite só os comandos que os seus clientes mandam; se eles chamam stored procedures, passe também um OnValidateProc. O exemplo está na wiki e no começo da unit RALMigRDWDatabase. Mantenha a autenticação do servidor ligada.';
  SBancoMotor = 'A conexão %s usa %s, e os módulos de banco da RAL trabalham com Firebird, SQLite, MySQL/MariaDB e PostgreSQL.';
  SBancoMotorFazer = 'Teste os datasets remotos com esse banco; se não atenderem, troque-os por rotas que respondem as consultas.';
  SBancoDef = 'A conexão %s usa ConnectionDefName (%s), que o módulo de banco da RAL não lê.';
  SBancoDefFazer = 'Escreva em Params de %s as configurações dessa definição (DriverID, Database, Server, User_Name, Password).';

{ the text of a plain literal, '' for anything else }
function SemAspas(const AValor: string): string;
begin
  Result := Trim(AValor);
  if (Length(Result) >= 2) and (Result[1] = #39) and (Result[Length(Result)] = #39) then
    Result := Copy(Result, 2, Length(Result) - 2)
  else
    Result := '';
end;

{ TAcaoBancoServidorLigar }

function TAcaoBancoServidorLigar.Achar(AFrm: TFormulario; const ANome: string;
  out AOnde: string): TNoFormulario;
var
  vForms: TList;
  vInt, vPonto: integer;
  vFrm: TFormulario;
  vForm, vNome: string;
begin
  AOnde := '';
  vNome := Trim(ANome);
  vPonto := Pos('.', vNome);
  Result := nil;
  if vNome = '' then
    Exit;
  if vPonto = 0 then
  begin
    Result := AFrm.AcharObjeto(vNome);
    Exit;
  end;
  vForm := Copy(vNome, 1, vPonto - 1);
  Delete(vNome, 1, vPonto);
  vForms := TList.Create;
  try
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vFrm := Formulario(TArquivoMigrado(vForms[vInt]));
      if (vFrm = nil) or (vFrm.RaizCount = 0) or not SameText(vFrm.Raiz.Nome, vForm) then
        Continue;
      Result := vFrm.AcharObjeto(vNome);
      if Result <> nil then
      begin
        AOnde := vForm;
        Exit;
      end;
    end;
  finally
    vForms.Free;
  end;
end;

function TAcaoBancoServidorLigar.AcharDriver(AFrm: TFormulario; AObj: TNoFormulario;
  out ALink: TNoFormulario; out AOnde: string): TNoFormulario;
var
  vLink, vOndeLink: string;
begin
  ALink := nil;
  Result := Achar(AFrm, AObj.Valor('RESTDriver'), AOnde);
  if Result = nil then
    Exit;
  vLink := Trim(Result.Valor('NativeLink'));
  if vLink = '' then
    Exit;
  if (AOnde <> '') and (Pos('.', vLink) = 0) then
    vLink := AOnde + '.' + vLink;
  ALink := Achar(AFrm, vLink, vOndeLink);
  if ALink <> nil then
    AOnde := vOndeLink;
end;

function TAcaoBancoServidorLigar.CodigoDoPooler(APas: TArquivoMigrado; const ANome: string;
  AFazer: boolean): boolean;
var
  vArqs: TList;
  vInt, i, vDono, vMembro: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vNovo: string;
  vMexeu: boolean;
begin
  Result := True;
  vArqs := TList.Create;
  try
    FCtx.Conjunto.Listar([taPas, taDpr, taLpr], vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if vArq.Apoio or (PosEx(LowerCase(ANome), LowerCase(vArq.Texto.Bytes)) = 0) then
        Continue;
      vMexeu := False;
      vAn := NovaAnalise(vArq, FCtx);
      try
        for i := 0 to vAn.Toks.Count - 1 do
        begin
          if not vAn.IdIs(i, ANome) or DentroDeDesativado(vArq, vAn.Toks[i].Inicio) then
            Continue;
          vDono := -1;
          if vAn.EhSimb(vAn.Toks.Anterior(i), '.') then
            vDono := vAn.Toks.Anterior(vAn.Toks.Anterior(i))
          else if vArq <> APas then
            Continue;  // another unit has something of the same name
          // the field of the class
          if (vDono < 0) and vAn.EhSimb(vAn.Toks.Proximo(i), ':') and
             ((vAn.ImplTok < 0) or (i < vAn.ImplTok)) then
            Continue;
          vMembro := vAn.Toks.Proximo(vAn.Toks.Proximo(i));
          if not (vAn.EhSimb(vAn.Toks.Proximo(i), '.') and
             (vAn.IdIs(vMembro, 'Active') or vAn.IdIs(vMembro, 'PoolerOffMessage'))) or
             ((vDono >= 0) and (not (vAn.EhId(vDono) or SameText(vAn.Fatia(vDono, vDono), 'Self')) or
              vAn.EhSimb(vAn.Toks.Anterior(vDono), '.'))) then
          begin
            // DM.Other.Name is not this pooler; anything else is a use to keep
            if (vArq = APas) or ((vDono >= 0) and vAn.EhId(vDono)) then
              Exit(False);
            Continue;
          end;
          if not AFazer then
            Continue;
          if vDono < 0 then
          begin
            vDono := i;
            vNovo := 'RDWPooler(Self, ' + #39 + ANome + #39 + ')';
          end
          else
            vNovo := 'RDWPooler(' + vAn.Fatia(vDono, vDono) + ', ' + #39 + ANome + #39 + ')';
          vArq.Texto.AdicionarEdicao(vAn.Toks[vDono].Inicio, vAn.Toks[i].Fim - vAn.Toks[vDono].Inicio, vNovo);
          Feito(vArq, vAn.Linha(i), Format(SBancoCodigo, [vAn.Fatia(vDono, vMembro), vNovo + '.' + vAn.N(vMembro)]));
          vMexeu := True;
        end;
        if vMexeu then
        begin
          if vAn.EhUnit then
            UsesUmaVez(vArq.Texto, 'RALMigRDWDatabase', suImplementation)
          else
            UsesUmaVez(vArq.Texto, 'RALMigRDWDatabase', suPrograma);
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vArqs.Free;
  end;
end;

function TAcaoBancoServidorLigar.Converter(AArq: TArquivoMigrado; AFrm: TFormulario;
  AObj: TNoFormulario): boolean;
var
  vPas: TArquivoMigrado;
  vDriver, vLink, vConexao: TNoFormulario;
  vOnde, vOndeCon, vMotor, vNomeCon, vClasse, vMetodo, vCorpo, vTexto, vParams, vMsg: string;
  vDrivers: TStringList;
  vPos, vFim: integer;
begin
  Result := False;
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if (vPas = nil) or (AFrm.RaizCount = 0) then
    Exit;
  vDriver := AcharDriver(AFrm, AObj, vLink, vOnde);
  if vDriver = nil then
    Exit;
  if vLink <> nil then
    vDriver := vLink;
  vDrivers := FRegra.Mapa('drivers');
  if vDrivers.IndexOfName(vDriver.Classe) < 0 then
    Exit;
  vMotor := vDrivers.Values[vDriver.Classe];
  vNomeCon := Trim(vDriver.Valor('Connection'));
  if vNomeCon = '' then
    Exit;
  // the driver may sit on another data module, next to its connection
  if (vOnde <> '') and (Pos('.', vNomeCon) = 0) then
    vNomeCon := vOnde + '.' + vNomeCon;
  vConexao := Achar(AFrm, vNomeCon, vOndeCon);
  if vConexao = nil then
    Exit;
  if SameText(vMotor, 'SQLDB') and SameText(vConexao.Classe, 'TZConnection') then
    vMotor := 'Zeos';

  vClasse := AFrm.Raiz.Classe;
  vMetodo := 'CriarRotas' + AObj.Nome;
  vCorpo := 'class procedure ' + vClasse + '.' + vMetodo +
    '(AServidor: TRALServer; const APrefixos: string);' + #10 + 'begin' + #10 +
    '  // RAL refuses the SQL of the clients (403) until a method of yours, given after APrefixos, accepts it' + #10 +
    '  RALMigRDWDatabaseLink(AServidor, Self, ' + #39 + AObj.Nome + #39 + ', ' + #39 + vNomeCon + #39 +
    ', ' + #39 + vMotor + #39 + ', APrefixos)';
  if SameText(AObj.Valor('Active'), 'False') then
    vCorpo := vCorpo + '.Pooler.Active := False';
  vCorpo := vCorpo + ';' + #10;
  vMsg := AObj.Valor('PoolerOffMessage');
  if (SemAspas(vMsg) <> '') and (SemAspas(vMsg) <> 'RESTPooler not active.') then
    vCorpo := vCorpo + '  RALMigRDWDatabaseLink(AServidor, Self, ' + #39 + AObj.Nome + #39 + ', ' + #39 +
      vNomeCon + #39 + ', ' + #39 + vMotor + #39 + ', APrefixos).Pooler.PoolerOffMessage := ' + vMsg + ';' + #10;
  vCorpo := vCorpo + 'end;' + #10;
  if not AcrescentarMetodo(vPas, vClasse, 'class procedure ' + vMetodo +
     '(AServidor: TRALServer; const APrefixos: string = ''/'');', vCorpo) then
    Exit;
  Result := True;
  AcrescentarUses(vPas, 'RALServer');
  GerarUnitDeApoio(FCtx, 'RALMigRDWDatabase', vPas);
  UsesUmaVez(vPas.Texto, 'RALMigRDWDatabase', suImplementation);
  UsesUmaVez(vPas.Texto, 'RALDB' + vMotor, suImplementation);

  Feito(AArq, AObj.LinhaInicio, Format(SBancoFeito, [AObj.Nome, vDriver.Nome, vClasse + '.' + AObj.Nome,
    vClasse + '.' + vMetodo, vNomeCon]));
  vTexto := TextoRegra(FRegra, 'comportamento', FCtx,
    ['classe', vClasse, 'nome', AObj.Nome, 'arquivo', vPas.Relativo, 'linha', '1']);
  if vTexto <> '' then
    FCtx.Resultado.AdicionarComportamento(FRegra.Id, RotuloDoPasso(FCtx), vTexto, '', FRegra.Wiki, FRegra.Topico);

  // the project does not reach its database until the developer says what runs
  FCtx.Resultado.AdicionarManual(FRegra.Id, vPas.Relativo, 1, Format(SBancoSQL, [vClasse + '.' + AObj.Nome]),
    Format(SBancoSQLFazer, [vClasse, vMetodo]), '', FRegra.Wiki);

  // what the form already tells about the database
  if SameText(vMotor, 'FireDAC') then
  begin
    if SemAspas(vConexao.Valor('ConnectionDefName')) <> '' then
      FCtx.Resultado.AdicionarManual(FRegra.Id, AArq.Relativo, vConexao.LinhaInicio,
        Format(SBancoDef, [vConexao.Nome, SemAspas(vConexao.Valor('ConnectionDefName'))]),
        Format(SBancoDefFazer, [vConexao.Nome]), '', FRegra.Wiki);
    vParams := vConexao.Valor('Params.Strings');
    vPos := Pos('driverid=', LowerCase(vParams));
    if vPos > 0 then
    begin
      Inc(vPos, Length('driverid='));
      vFim := vPos;
      while (vFim <= Length(vParams)) and (vParams[vFim] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
        Inc(vFim);
      vParams := Copy(vParams, vPos, vFim - vPos);
      if Pos(',' + LowerCase(vParams) + ',', ',fb,ib,sqlite,mysql,pg,') = 0 then
        FCtx.Resultado.AdicionarManual(FRegra.Id, AArq.Relativo, vConexao.LinhaInicio,
          Format(SBancoMotor, [vConexao.Nome, vParams]), SBancoMotorFazer, '', FRegra.Wiki);
    end;
  end;

  // the pooler leaves with its field when the code only turns it on and off
  if CodigoDoPooler(vPas, AObj.Nome, False) then
  begin
    CodigoDoPooler(vPas, AObj.Nome, True);
    RemoverObjetoESeuCampo(AArq, AFrm, AObj);
  end
  else
    AFrm.TirarObjeto(AObj);
end;

procedure TAcaoBancoServidorLigar.Executar;
var
  vForms, vNos: TList;
  vDrivers: TStringList;
  vInt, vNo, vUso: integer;
  vArq: TArquivoMigrado;
  vFrm: TFormulario;
  vObj, vDriver, vLink: TNoFormulario;
  vOnde: string;
  vEmUso: boolean;
begin
  vForms := TList.Create;
  vNos := TList.Create;
  vDrivers := TStringList.Create;
  try
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if (vFrm = nil) or (vFrm.RaizCount = 0) then
        Continue;
      vDrivers.Clear;
      vNos.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        if not TemNaLista(FRegra.Lista('poolers'), vObj.Classe) then
          Continue;
        vDriver := AcharDriver(vFrm, vObj, vLink, vOnde);
        if Converter(vArq, vFrm, vObj) then
        begin
          if (vFrm.AcharObjeto(vDriver.Nome) = vDriver) and (vDrivers.IndexOf(vDriver.Nome) < 0) then
            vDrivers.AddObject(vDriver.Nome, vDriver);
          if (vLink <> nil) and (vFrm.AcharObjeto(vLink.Nome) = vLink) and
             (vDrivers.IndexOf(vLink.Nome) < 0) then
            vDrivers.AddObject(vLink.Nome, vLink);
          vNos[vNo] := nil;
        end;
      end;
      // the drivers no pooler of the form needs any more
      for vUso := 0 to vDrivers.Count - 1 do
      begin
        vEmUso := False;
        for vNo := 0 to vNos.Count - 1 do
          if (vNos[vNo] <> nil) and TemNaLista(FRegra.Lista('poolers'), TNoFormulario(vNos[vNo]).Classe) and
             (SameText(Trim(TNoFormulario(vNos[vNo]).Valor('RESTDriver')), vDrivers[vUso]) or
              ((AcharDriver(vFrm, TNoFormulario(vNos[vNo]), vLink, vOnde) <> nil) and
               (vLink <> nil) and SameText(vLink.Nome, vDrivers[vUso]))) then
            vEmUso := True;
        if not vEmUso then
          RemoverObjetoESeuCampo(vArq, vFrm, TNoFormulario(vDrivers.Objects[vUso]));
      end;
    end;
  finally
    vDrivers.Free;
    vNos.Free;
    vForms.Free;
  end;
end;

initialization
  RegistrarAcao(arBancoServidorLigar, TAcaoBancoServidorLigar);

end.
