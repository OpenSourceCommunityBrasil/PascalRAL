/// Conversions that lean on a support unit of src/modelos, written into the
/// project when one of them happens:
///   propriedade-apoio  what the server of the other framework had as a property
///                      and RAL keeps in a plugin or module: `X.RootPath` ->
///                      `RDWFiles(X).RootPath`
///   tipo-apoio         a type with a counterpart in the support unit, when every
///                      use of the variable is one the counterpart has
///   apoio-usar         the unit goes to every file that uses what its class helpers
///                      add to a component of the project
///   criacao-completar  properties a component created in code needs right away
unit RALMig.Acoes.Apoio;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  RALMig.Texto, RALMig.Tokens, RALMig.Regras, RALMig.Tipos, RALMig.Formulario, RALMig.&Uses;

type
  /// `propriedade-apoio`: params `mapa` (property -> expression, %s being the
  /// receiver), `receptores` (classes of the receiver) and `unit`
  TAcaoPropriedadeApoio = class(TAcaoMigracao)
  private
    /// Components of the project's forms whose class is a receiver
    FNomes: TStringList;
    procedure ColetarNomes(ARegra: TRegraMigracao; AContexto: TContextoMigracao);
  public
    constructor Create; override;
    destructor Destroy; override;
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `tipo-apoio`: params `tipos`, `qualificadores` (units that may qualify the
  /// type), `para`, `unit` and `membros` (what `para` has)
  TAcaoTipoApoio = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `apoio-usar`: params `unit`, `classes` (the classes the helpers of the unit
  /// extend), `membros` (what they add or replace) and `identificadores` (other
  /// names of the unit)
  TAcaoApoioUsar = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `criacao-completar`: after `X := TClass.Create(...)`, with a class of the list
  /// `classes`, writes `X.Property := value` for each pair of `atribuicoes`
  TAcaoCriacaoCompletar = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

implementation

uses
  RALMig.Acoes.Codigo;

resourcestring
  SApoioPropriedade = '%s agora é %s: a unit %s, criada no seu projeto, leva o valor para o RAL';
  SApoioUnit = 'A unit %s, criada no seu projeto, entrou no uses: ela mantém em %s o que o seu código usava no REST DataWare';
  SCriacaoCompleta = '%s: acrescentado %s';
  SApoioTipo = '%s: %s agora é %s, com o mesmo formato de texto do REST DataWare';

const
  CTiposCodigo = [taPas, taDpr, taLpr];

/// Section of the token: the uses clause that has to list what it needs
function SecaoDe(AAn: TAnalise; ATok: integer): TSecaoUses;
begin
  if not AAn.EhUnit then
    Result := suPrograma
  else if (AAn.ImplTok >= 0) and (ATok > AAn.ImplTok) then
    Result := suImplementation
  else
    Result := suInterface;
end;

{ TAcaoPropriedadeApoio }

constructor TAcaoPropriedadeApoio.Create;
begin
  inherited Create;
  FNomes := TStringList.Create;
  FNomes.CaseSensitive := False;
end;

destructor TAcaoPropriedadeApoio.Destroy;
begin
  FNomes.Free;
  inherited Destroy;
end;

procedure TAcaoPropriedadeApoio.ColetarNomes(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao);
var
  vForms: TList;
  vClasses: TStringList;
  vInt: integer;
  vFrm: TFormulario;

  procedure Descer(ANo: TNoFormulario);
  var
    vF: integer;
  begin
    if (vClasses.IndexOf(ANo.Classe) >= 0) and (FNomes.IndexOf(ANo.Nome) < 0) then
      FNomes.Add(ANo.Nome);
    for vF := 0 to ANo.FilhoCount - 1 do
      Descer(ANo.Filhos[vF]);
  end;

begin
  FNomes.Clear;
  vClasses := ListaDeRegra(ARegra, 'receptores');
  vForms := TList.Create;
  try
    vClasses.CaseSensitive := False;
    AContexto.Conjunto.Listar([taForm], vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vFrm := nil;
      try
        try
          vFrm := TFormulario.Create(TArquivoMigrado(vForms[vInt]).Texto);
          if vFrm.RaizCount > 0 then
            Descer(vFrm.Raiz);
        except
          on EFormularioInvalido do ;
        end;
      finally
        vFrm.Free;
      end;
    end;
  finally
    vForms.Free;
    vClasses.Free;
  end;
end;

function TAcaoPropriedadeApoio.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vClasses, vMapa: TStringList;
  vInt, i, vIni, vVer: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vReceptor, vNovo, vTxt: string;
  vFez, vToken: boolean;
begin
  Result := True;
  vFez := False;
  vToken := False;
  vArqs := TList.Create;
  vClasses := ListaDeRegra(ARegra, 'receptores');
  vMapa := ARegra.Mapa('mapa');
  try
    ColetarNomes(ARegra, AContexto);
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra) * CTiposCodigo, vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      vAn := NovaAnalise(vArq, AContexto);
      try
        i := 0;
        while (i >= 0) and (i < vAn.Toks.Count) do
        begin
          if vAn.EhId(i) and (vMapa.IndexOfName(vAn.N(i)) >= 0) and (vAn.Toks.Anterior(i) >= 0) and
             vAn.EhSimb(vAn.Toks.Anterior(i), '.') and not DentroDeDesativado(vArq, vAn.Toks[i].Inicio) then
          begin
            vIni := vAn.InicioDesignador(i);
            if vIni >= 0 then
            begin
              vVer := vAn.Veredito(i, vClasses);
              // `OtherForm.Server.Property`: the name of a server of some form will do
              if (vVer = vDesconhecido) and
                 (FNomes.IndexOf(vAn.N(vAn.Toks.Anterior(vAn.Toks.Anterior(i)))) >= 0) then
                vVer := vSim;
              if vVer = vSim then
              begin
                vReceptor := vAn.Fatia(vIni, vAn.Toks.Anterior(vAn.Toks.Anterior(i)));
                vNovo := StringReplace(vMapa.Values[vAn.N(i)], '%s', vReceptor, []);
                vArq.Texto.AdicionarEdicao(vAn.Toks[vIni].Inicio,
                  vAn.Toks[i].Fim - vAn.Toks[vIni].Inicio, vNovo);
                UsesUmaVez(vArq.Texto, ARegra.Param('unit'), SecaoDe(vAn, i));
                GerarUnitDeApoio(AContexto, ARegra.Param('unit'), vArq);
                AddFeito(AContexto, ARegra, vAn, i, Format(SApoioPropriedade,
                  [vAn.Fatia(vIni, i), vNovo, ARegra.Param('unit')]));
                vFez := True;
              end;
            end;
          end
          else if vAn.IdIs(i, 'rdwAOBearer') or vAn.IdIs(i, 'rdwAOToken') then
            vToken := True;
          i := vAn.Toks.Proximo(i);
        end;
      finally
        vAn.Free;
      end;
    end;
    if vFez then
    begin
      vTxt := TextoRegra(ARegra, 'comportamento', AContexto, []);
      if (vTxt <> '') and (vToken or not SameText(ARegra.Param('unit'), 'RALMigRDWAuth')) and
         (AContexto.Passo <> nil) then
        AContexto.Resultado.AdicionarComportamento(ARegra.Id, AContexto.Passo.Rotulo, vTxt, '',
          ARegra.Wiki, ARegra.Topico);
    end;
  finally
    vClasses.Free;
    vArqs.Free;
  end;
end;

{ TAcaoTipoApoio }

function TAcaoTipoApoio.Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vTipos, vQualif, vMembros, vNomes: TStringList;
  vEdIni, vEdTam: array of integer;
  vInt, i, k, m, vTipoIni, vAte, vProx: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vServe: boolean;

  /// Whether the token is the type; AIni is where its qualifier starts
  function EhTipo(ATok: integer; out AIni: integer): boolean;
  var
    vAnt: integer;
  begin
    AIni := ATok;
    Result := (ATok >= 0) and vAn.EhId(ATok) and (vTipos.IndexOf(vAn.N(ATok)) >= 0);
    if not Result then
      Exit;
    vAnt := vAn.Toks.Anterior(ATok);
    if (vAnt >= 0) and vAn.EhSimb(vAnt, '.') then
    begin
      AIni := vAn.Toks.Anterior(vAnt);
      Result := vQualif.IndexOf(vAn.N(AIni)) >= 0;
    end
    else
      Result := not SameText(vAn.N(ATok), 'TJSONValue') or not JsonNativo(vArq);
  end;

  procedure Trocar(AIni, AFim: integer);
  begin
    SetLength(vEdIni, Length(vEdIni) + 1);
    SetLength(vEdTam, Length(vEdTam) + 1);
    vEdIni[High(vEdIni)] := vAn.Toks[AIni].Inicio;
    vEdTam[High(vEdTam)] := vAn.Toks[AFim].Fim - vAn.Toks[AIni].Inicio;
  end;

  /// `[Unit.]TType.Create` starting at the token: the token of the type, or -1
  function CriaTipo(ATok: integer; out AIni: integer): integer;
  begin
    Result := ATok;
    if (ATok >= 0) and vAn.EhId(ATok) and vAn.EhSimb(vAn.Toks.Proximo(ATok), '.') and
       (vQualif.IndexOf(vAn.N(ATok)) >= 0) then
      Result := vAn.Toks.Proximo(vAn.Toks.Proximo(ATok));
    if not EhTipo(Result, AIni) or not vAn.EhSimb(vAn.Toks.Proximo(Result), '.') or
       not vAn.IdIs(vAn.Toks.Proximo(vAn.Toks.Proximo(Result)), 'Create') then
      Result := -1;
  end;

begin
  Result := True;
  vArqs := TList.Create;
  vNomes := TStringList.Create;
  vTipos := ListaDeRegra(ARegra, 'tipos');
  vQualif := ListaDeRegra(ARegra, 'qualificadores');
  vMembros := ListaDeRegra(ARegra, 'membros');
  try
    vNomes.CaseSensitive := False;
    vTipos.CaseSensitive := False;
    vQualif.CaseSensitive := False;
    vMembros.CaseSensitive := False;
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra) * CTiposCodigo, vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      vAn := NovaAnalise(vArq, AContexto);
      try
        i := 0;
        while (i >= 0) and (i < vAn.Toks.Count) do
        begin
          // the declaration `Name[, Name]: [Unit.]TType;`
          if EhTipo(i, vTipoIni) and vAn.EhSimb(vAn.Toks.Anterior(vTipoIni), ':') and
             (vAn.EhSimb(vAn.Toks.Proximo(i), ';') or vAn.EhSimb(vAn.Toks.Proximo(i), ')')) and
             not DentroDeDesativado(vArq, vAn.Toks[i].Inicio) then
          begin
            vNomes.Clear;
            SetLength(vEdIni, 0);
            SetLength(vEdTam, 0);
            k := vAn.Toks.Anterior(vAn.Toks.Anterior(vTipoIni));
            while (k >= 0) and vAn.EhId(k) do
            begin
              vNomes.Add(vAn.N(k));
              if not vAn.EhSimb(vAn.Toks.Anterior(k), ',') then
                Break;
              k := vAn.Toks.Anterior(vAn.Toks.Anterior(k));
            end;
            Trocar(vTipoIni, i);
            // every use, up to the end of the routine (of the file for a field)
            vAte := vAn.Toks.Count - 1;
            if vAn.RotinaDe(i) >= 0 then
            begin
              m := k;
              while (m > 0) and not (vAn.EhPal(m, 'procedure') or vAn.EhPal(m, 'function') or
                vAn.EhPal(m, 'constructor') or vAn.EhPal(m, 'destructor')) do
                m := vAn.Toks.Anterior(m);
              if vAn.FimDaRotina(m) > i then
                vAte := vAn.FimDaRotina(m);
            end;
            vServe := vNomes.Count > 0;
            k := vAn.Toks.Proximo(i);
            while vServe and (k >= 0) and (k <= vAte) do
            begin
              if vAn.EhId(k) and (vNomes.IndexOf(vAn.N(k)) >= 0) and
                 not vAn.EhSimb(vAn.Toks.Anterior(k), '.') then
              begin
                vProx := vAn.Toks.Proximo(k);
                if vAn.EhSimb(vProx, '.') then
                  vServe := vMembros.IndexOf(vAn.N(vAn.Toks.Proximo(vProx))) >= 0
                else if vAn.EhSimb(vProx, ':=') then
                begin
                  m := CriaTipo(vAn.Toks.Proximo(vProx), vTipoIni);
                  if m >= 0 then
                    Trocar(vTipoIni, m)
                  else
                    vServe := vAn.EhPal(vAn.Toks.Proximo(vProx), 'nil');
                end
                else
                  // FreeAndNil(Name), Assigned(Name)
                  vServe := vAn.EhSimb(vProx, ')') and vAn.EhSimb(vAn.Toks.Anterior(k), '(') and
                    (vAn.IdIs(vAn.Toks.Anterior(vAn.Toks.Anterior(k)), 'FreeAndNil') or
                     vAn.IdIs(vAn.Toks.Anterior(vAn.Toks.Anterior(k)), 'Assigned'));
              end;
              k := vAn.Toks.Proximo(k);
            end;
            if vServe and (Length(vEdIni) > 0) then
            begin
              for m := 0 to High(vEdIni) do
                vArq.Texto.AdicionarEdicao(vEdIni[m], vEdTam[m], ARegra.Param('para'));
              UsesUmaVez(vArq.Texto, ARegra.Param('unit'), SecaoDe(vAn, i));
              GerarUnitDeApoio(AContexto, ARegra.Param('unit'), vArq);
              AddFeito(AContexto, ARegra, vAn, i, Format(SApoioTipo, [vNomes[0], vAn.N(i), ARegra.Param('para')]));
            end;
          end;
          i := vAn.Toks.Proximo(i);
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vMembros.Free;
    vQualif.Free;
    vTipos.Free;
    vNomes.Free;
    vArqs.Free;
  end;
end;

{ TAcaoApoioUsar }

function TAcaoApoioUsar.Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vClasses, vMembros, vOutros: TStringList;
  vComps: TIndiceComponentes;
  vInt, i, k, vIni, vFim, vOnde: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vTipo: string;
begin
  Result := True;
  vArqs := TList.Create;
  vClasses := ListaDeRegra(ARegra, 'classes');
  vMembros := ListaDeRegra(ARegra, 'membros');
  vOutros := ListaDeRegra(ARegra, 'identificadores');
  vComps := TIndiceComponentes.Create(AContexto);
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra) * CTiposCodigo, vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if vArq.Apoio then
        Continue;
      vAn := NovaAnalise(vArq, AContexto);
      try
        vOnde := -1;
        vTipo := '';
        i := 0;
        while (vOnde < 0) and (i >= 0) and (i < vAn.Toks.Count) do
        begin
          if vAn.EhId(i) and vAn.EhSimb(vAn.Toks.Anterior(i), '.') then
          begin
            // `Dataset.Open`, `DM.Dataset.Open`
            if TemNaLista(vMembros, vAn.N(i)) then
            begin
              vIni := vAn.InicioDesignador(i);
              if vIni >= 0 then
                vTipo := vComps.TipoDesignador(vAn, vIni, vAn.Toks.Anterior(vAn.Toks.Anterior(i)));
              if (vIni >= 0) and TemNaLista(vClasses, vTipo) then
                vOnde := vIni;
            end;
          end
          else if vAn.EhId(i) and TemNaLista(vOutros, vAn.N(i)) then
          begin
            // `Client.TypeRequest := trHttps` is of a class that does not need the unit
            k := vAn.Toks.Anterior(i);
            vTipo := '';
            if vAn.EhSimb(k, ':=') or vAn.EhSimb(k, '=') or vAn.EhSimb(k, '<>') then
            begin
              k := vAn.Toks.Anterior(k);
              if vAn.EhId(k) and vAn.EhSimb(vAn.Toks.Anterior(k), '.') then
              begin
                vIni := vAn.InicioDesignador(k);
                if vIni >= 0 then
                  vTipo := vComps.TipoDesignador(vAn, vIni, vAn.Toks.Anterior(vAn.Toks.Anterior(k)));
              end;
            end;
            if (vTipo = '') or TemNaLista(vClasses, vTipo) then
            begin
              vTipo := vAn.N(i);
              vOnde := i;
            end;
          end
          else if vAn.EhPal(i, 'with') then
          begin
            // `with DM.Dataset, Other do`
            k := vAn.Toks.Proximo(i);
            vIni := k;
            while (vOnde < 0) and (k >= 0) and (k < vAn.Toks.Count) and (vIni >= 0) do
            begin
              if vAn.EhSimb(k, ',') or vAn.EhPal(k, 'do') then
              begin
                vFim := vAn.Toks.Anterior(k);
                vTipo := vComps.TipoDesignador(vAn, vIni, vFim);
                if TemNaLista(vClasses, vTipo) then
                  vOnde := vIni;
                if vAn.EhPal(k, 'do') then
                  Break;
                vIni := vAn.Toks.Proximo(k);
              end
              else if vAn.EhSimb(k, '(') or vAn.EhSimb(k, '[') then
                k := vAn.Fecha(k);
              k := vAn.Toks.Proximo(k);
            end;
          end;
          if (vOnde >= 0) and DentroDeDesativado(vArq, vAn.Toks[vOnde].Inicio) then
            vOnde := -1;
          i := vAn.Toks.Proximo(i);
        end;
        if vOnde < 0 then
          Continue;
        // a field or a parameter of the interface part may have a type of the unit
        if vAn.EhUnit then
          UsesUmaVez(vArq.Texto, ARegra.Param('unit'), suInterface)
        else
          UsesUmaVez(vArq.Texto, ARegra.Param('unit'), suPrograma);
        GerarUnitDeApoio(AContexto, ARegra.Param('unit'), vArq);
        AddFeito(AContexto, ARegra, vAn, vOnde, Format(SApoioUnit, [ARegra.Param('unit'), vTipo]));
      finally
        vAn.Free;
      end;
    end;
  finally
    vComps.Free;
    vOutros.Free;
    vMembros.Free;
    vClasses.Free;
    vArqs.Free;
  end;
end;

{ TAcaoCriacaoCompletar }

function TAcaoCriacaoCompletar.Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vClasses, vPares: TStringList;
  vInt, i, k, vAlvoIni, vAlvoFim, vFim, vAntes: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vAlvo, vNovo, vRecuo, vLinhas: string;
begin
  Result := True;
  vArqs := TList.Create;
  vClasses := ListaDeRegra(ARegra, 'classes');
  vPares := ARegra.Mapa('atribuicoes');
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra) * CTiposCodigo, vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if vArq.Apoio then
        Continue;
      vAn := NovaAnalise(vArq, AContexto);
      try
        i := -1;
        while i < vAn.Toks.Count - 1 do
        begin
          Inc(i);
          // `X := TClass.Create...;` as a statement of its own
          if not (vAn.EhId(i) and TemNaLista(vClasses, vAn.N(i)) and
             vAn.EhSimb(vAn.Toks.Proximo(i), '.') and vAn.IdIs(vAn.Toks.Proximo(vAn.Toks.Proximo(i)), 'Create') and
             vAn.EhSimb(vAn.Toks.Anterior(i), ':=')) or DentroDeDesativado(vArq, vAn.Toks[i].Inicio) then
            Continue;
          vAlvoFim := vAn.Toks.Anterior(vAn.Toks.Anterior(i));
          vAlvoIni := vAlvoFim;
          while vAn.EhSimb(vAn.Toks.Anterior(vAlvoIni), '.') do
            vAlvoIni := vAn.Toks.Anterior(vAn.Toks.Anterior(vAlvoIni));
          if not vAn.EhId(vAlvoIni) and not SameText(vAn.Fatia(vAlvoIni, vAlvoIni), 'Self') then
            Continue;
          vFim := vAn.FimDoComando(vAlvoIni);
          if vFim < i then
            Continue;
          vAlvo := vAn.Fatia(vAlvoIni, vAlvoFim);
          vRecuo := RecuoEm(vArq.Texto, vAn.Toks[vAlvoIni].Inicio);
          vNovo := '';
          vLinhas := '';
          for k := 0 to vPares.Count - 1 do
          begin
            // written by an earlier run
            if vAn.EhSimb(vAn.Toks.Proximo(vFim), ';') and
               SameText(vAn.Fatia(vAn.Toks.Proximo(vAn.Toks.Proximo(vFim)),
                 vAn.Toks.Proximo(vAn.Toks.Proximo(vFim))), vAlvo) and
               (Pos(LowerCase(vAlvo + '.' + vPares.Names[k]),
                LowerCase(vAn.Fatia(vFim, vAn.ProxPV(vAn.Toks.Proximo(vAn.Toks.Proximo(vFim)))))) > 0) then
              Continue;
            vLinhas := vLinhas + ';' + #10 + vRecuo + vAlvo + '.' + vPares.Names[k] + ' := ' + vPares.ValueFromIndex[k];
            if vNovo <> '' then
              vNovo := vNovo + ', ';
            vNovo := vNovo + vPares.Names[k] + ' := ' + vPares.ValueFromIndex[k];
          end;
          if vLinhas = '' then
            Continue;
          // a branch of an if, or the body of a loop, becomes a block
          vAntes := vAn.Toks.Anterior(vAlvoIni);
          if vAn.EhPal(vAntes, 'then') or vAn.EhPal(vAntes, 'else') or vAn.EhPal(vAntes, 'do') or
             vAn.EhSimb(vAntes, ':') then
          begin
            vArq.Texto.AdicionarEdicao(vAn.Toks[vAlvoIni].Inicio, 0, 'begin' + #10 + vRecuo + '  ');
            vLinhas := StringReplace(vLinhas, #10, #10 + '  ', [rfReplaceAll]) + ';' + #10 + vRecuo + 'end';
          end;
          vArq.Texto.AdicionarEdicao(vAn.Toks[vFim].Fim, 0, vArq.Texto.NormalizarFimDeLinha(vLinhas));
          if ARegra.Param('unit') <> '' then
            UsesUmaVez(vArq.Texto, ARegra.Param('unit'), SecaoDe(vAn, i));
          AddFeito(AContexto, ARegra, vAn, i, Format(SCriacaoCompleta, [vAlvo, vNovo]));
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vClasses.Free;
    vArqs.Free;
  end;
end;

initialization
  RegistrarAcao(arApoioUsar, TAcaoApoioUsar);
  RegistrarAcao(arCriacaoCompletar, TAcaoCriacaoCompletar);
  RegistrarAcao(arPropriedadeApoio, TAcaoPropriedadeApoio);
  RegistrarAcao(arTipoApoio, TAcaoTipoApoio);

end.
