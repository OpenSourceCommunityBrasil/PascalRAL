/// Reads what the compiler and the linker say when a package or the IDE build
/// fails and turns it into short blocks a person can act on, LCL-free: the same
/// code serves the GUI, the CLI and the tests. The raw output keeps going to
/// the log file; the blocks come before the summary:
///   FALHA: what failed — CAUSA: one sentence — O QUE FAZER: the action
/// plus the first relevant error line.
unit RALInst.Falhas;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, RALInst.Catalogo;

type
  /// One problem of the run, already in words.
  TFalha = class
  public
    /// What failed: 'SynopseRAL ficou de fora', 'a reconstrução da IDE'
    Quem: string;
    Causa: string;
    Acao: string;
    /// First relevant error line of the tool (Error/Fatal/ld undefined reference)
    Erro: string;
  end;

  /// The problems of a run, in the order they happened.
  TFalhas = class
  private
    FLista: TObjectList;
    function GetCount: integer;
    function GetItem(AIndex: integer): TFalha;
  public
    constructor Create;
    destructor Destroy; override;
    function Adicionar(const AQuem, ACausa, AAcao, AErro: string): TFalha;
    /// A package the compiler refused: the first error, and when the package
    /// uses a downloaded dependency (ADependencias, 'mORMot2 master 18b2c46')
    /// an API that is missing points at its version
    procedure AdicionarCompilacao(const APacote: string; ASaida: TStrings;
      const ADependencias: string);
    /// The IDE rebuild failed at the link: AIgnorados are the packages left
    /// out of the IDE's list so it could link, AUnidades the units the
    /// unresolved symbols came from
    procedure AdicionarLink(ASaida: TStrings; APacotes, AUnidades: TStrings;
      ARefeito: boolean);
    /// Anything else: the first error line of the tool
    procedure AdicionarGenerica(const AQuem: string; ASaida: TStrings;
      const ACausa, AAcao: string);
    procedure Limpar;
    /// The block for the log ('' when nothing failed)
    function Bloco: string;

    property Count: integer read GetCount;
    property Itens[AIndex: integer]: TFalha read GetItem; default;
  end;

/// The first Error:/Fatal: line of a compiler output as 'File.pas(l,c): text',
/// '' when there is none
function PrimeiroErroCompilador(ASaida: TStrings): string;
/// The output is a link failure (the compiler's 'Error while linking', ld's
/// unresolved symbols or a missing -l library)
function FalhaDeLink(ASaida: TStrings): boolean;
/// Fills ALinhas with the linker's "undefined reference" lines (whatever the
/// language of ld) and returns how many
function ReferenciasIndefinidas(ASaida, ALinhas: TStrings): integer;
/// Of those lines: the packages of the catalog the objects/sources belong to
/// (APacotes, names; by compiled/lazarus/<cpu-os>/<package>/ in the object
/// path, or by the unit file name), the units found that no package owns
/// (AUnidades, 'custapache24') and the missing symbols (ASimbolos). A static
/// library that cannot be linked belongs to the package whose unit asks for
/// it ($LINKLIB)
procedure CulpadosDoLink(ASaida: TStrings; ACatalogo: TCatalogo;
  APacotes, AUnidades, ASimbolos: TStrings);
/// The static libraries (libx.a) the linker could not find or resolve, in the
/// order they show up
procedure BibliotecasDoLink(ASaida, ABibliotecas: TStrings);
/// A line the screen does not need (FPC Hint/Note/Info and its numbered
/// progress lines, lazbuild's Registering package link...): it only goes to
/// the log file. Error, Fatal and the Warnings of the RAL packages never are
function LinhaRuido(const ALinha: string): boolean;
/// A folder of an IDE: Warnings of the compiler about its own sources are
/// noise too (they are not the RAL's). Any thread
procedure AcrescentarRaizDeRuido(const ARaiz: string);

implementation

uses
  StrUtils, RALInst.Mensagens;

var
  GRaizes: TStringList;
  GSecao: TRTLCriticalSection;

procedure AcrescentarRaizDeRuido(const ARaiz: string);
var
  vRaiz: string;
begin
  if Trim(ARaiz) = '' then
    Exit;
  vRaiz := IncludeTrailingPathDelimiter(Trim(ARaiz));
  EnterCriticalSection(GSecao);
  try
    if GRaizes.IndexOf(vRaiz) < 0 then
      GRaizes.Add(vRaiz);
  finally
    LeaveCriticalSection(GSecao);
  end;
end;

function LinhaRuido(const ALinha: string): boolean;
var
  vInt, vPos: integer;
begin
  Result := False;
  if ALinha = '' then
    Exit;
  // lazbuild e lazarus: Hint/Note/Info (Registering package link, Opt:, Param[])
  if (Pos('Hint: (laz', ALinha) = 1) or (Pos('Note: (laz', ALinha) = 1) or
     (Pos('Info: (laz', ALinha) = 1) then
    Exit(True);
  // o compilador: 'arquivo(l,c) Hint: (5023) ...' ou 'Hint: (11030) ...'
  if (Pos(' Hint: (', ALinha) > 0) or (Pos(' Note: (', ALinha) > 0) or
     (Pos('Hint: (', ALinha) = 1) or (Pos('Note: (', ALinha) = 1) then
    Exit(True);
  // o contador de memoria do compilador: '600 7.632/9.184 Kb Used'
  if (Length(ALinha) > 8) and (Copy(ALinha, Length(ALinha) - 7, 8) = ' Kb Used') and
     (ALinha[1] in ['0'..'9']) then
    Exit(True);
  // as linhas de andamento '(3104) Compiling x.pas'
  if (ALinha[1] = '(') then
  begin
    vPos := Pos(') ', ALinha);
    if (vPos > 2) and (vPos <= 7) then
    begin
      Result := True;
      for vInt := 2 to vPos - 1 do
        if not (ALinha[vInt] in ['0'..'9']) then
          Exit(False);
      // o que o compilador diz do fim (Error while linking...) nunca some
      if Result and (Pos('Error', ALinha) > 0) then
        Result := False;
      Exit;
    end;
  end;
  // avisos do compilador sobre as fontes da propria IDE
  if Pos(' Warning: (', ALinha) > 0 then
  begin
    EnterCriticalSection(GSecao);
    try
      for vInt := 0 to Pred(GRaizes.Count) do
        if Pos(GRaizes[vInt], ALinha) = 1 then
          Exit(True);
    finally
      LeaveCriticalSection(GSecao);
    end;
  end;
end;

function PrimeiroErroCompilador(ASaida: TStrings): string;
var
  vInt, vPos: integer;
  vLinha, vMarca: string;
begin
  Result := '';
  for vInt := 0 to Pred(ASaida.Count) do
  begin
    vLinha := ASaida[vInt];
    for vMarca in TStringArray.Create(' Error: ', ' Fatal: ') do
    begin
      vPos := Pos(vMarca, vLinha);
      if vPos > 0 then
        Exit(ExtractFileName(Trim(Copy(vLinha, 1, vPos - 1))) + ': ' +
             Trim(Copy(vLinha, vPos + Length(vMarca), MaxInt)));
    end;
    if (Copy(vLinha, 1, 7) = 'Error: ') or (Copy(vLinha, 1, 7) = 'Fatal: ') then
      Exit(Trim(Copy(vLinha, 8, MaxInt)));
  end;
end;

const
  // o ld traduz a mensagem: o simbolo vem sempre entre aspas ou apostrofos
  MarcasIndefinida: array[0..4] of string = (
    'undefined reference to', 'referência não definida para',
    'referencia sin definir a', 'référence indéfinie vers',
    'undefined symbol');

function MarcaIndefinida(const ALinha: string; out APos, ATam: integer): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := 0 to High(MarcasIndefinida) do
  begin
    APos := Pos(MarcasIndefinida[vInt], ALinha);
    if APos > 0 then
    begin
      ATam := Length(MarcasIndefinida[vInt]);
      Exit(True);
    end;
  end;
end;

/// The static library a link error speaks of, '' when it is about none:
///   Can't open object file: libbrotli.a
///   Undefined symbol: __imp_BrotliX (first seen in libbrotli.a(memory.o))
function BibliotecaDe(const ALinha: string): string;
const
  cMarcas: array[0..1] of string = ('open object file: ', 'first seen in ');
var
  vInt, vPos, vFim: integer;
begin
  Result := '';
  for vInt := 0 to High(cMarcas) do
  begin
    vPos := Pos(cMarcas[vInt], ALinha);
    if vPos = 0 then
      Continue;
    Result := Copy(ALinha, vPos + Length(cMarcas[vInt]), MaxInt);
    vFim := Pos('.a', Result);
    if vFim = 0 then
      Exit('');
    Result := Copy(Result, 1, vFim + 1);
    Exit(ExtractFileName(StringReplace(Result, '\', '/', [rfReplaceAll])));
  end;
end;

procedure BibliotecasDoLink(ASaida, ABibliotecas: TStrings);
var
  vInt: integer;
  vNome: string;
begin
  ABibliotecas.Clear;
  for vInt := 0 to Pred(ASaida.Count) do
  begin
    vNome := BibliotecaDe(ASaida[vInt]);
    if (vNome <> '') and (ABibliotecas.IndexOf(vNome) < 0) then
      ABibliotecas.Add(vNome);
  end;
end;

/// A unit of the package asks for one of the libraries ($LINKLIB)
function PedeBiblioteca(const ARaiz: string; APacote: TPacote;
  ABibliotecas: TStrings): boolean;
var
  vFonte: TStringList;
  vUni, vLin, vBib: integer;
  vArq: string;
begin
  Result := False;
  vFonte := TStringList.Create;
  try
    for vUni := 0 to Pred(APacote.Unidades.Count) do
    begin
      vArq := IncludeTrailingPathDelimiter(ARaiz) +
              SetDirSeparators(APacote.Unidades[vUni]);
      if not FileExists(vArq) then
        Continue;
      vFonte.LoadFromFile(vArq);
      for vLin := 0 to Pred(vFonte.Count) do
        if ContainsText(vFonte[vLin], '{$LINKLIB') then
          for vBib := 0 to Pred(ABibliotecas.Count) do
            if ContainsText(vFonte[vLin], ABibliotecas[vBib]) then
              Exit(True);
    end;
  finally
    vFonte.Free;
  end;
end;

function FalhaDeLink(ASaida: TStrings): boolean;
var
  vInt, vPos, vTam: integer;
begin
  Result := False;
  for vInt := 0 to Pred(ASaida.Count) do
    if (Pos('Error while linking', ASaida[vInt]) > 0) or
       (BibliotecaDe(ASaida[vInt]) <> '') or
       (Pos('Linking failed', ASaida[vInt]) > 0) or
       MarcaIndefinida(ASaida[vInt], vPos, vTam) then
      Exit(True);
end;

function ReferenciasIndefinidas(ASaida, ALinhas: TStrings): integer;
var
  vInt, vPos, vTam: integer;
begin
  ALinhas.Clear;
  for vInt := 0 to Pred(ASaida.Count) do
    if MarcaIndefinida(ASaida[vInt], vPos, vTam) then
      ALinhas.Add(ASaida[vInt]);
  Result := ALinhas.Count;
end;

/// The symbol of an unresolved-reference line: what comes between the quotes
/// after the marker ('"ap_rwrite"', "'ap_rwrite'", a back quote...)
function SimboloDe(const ALinha: string): string;
var
  vPos, vTam, vIni, vFim: integer;
begin
  Result := '';
  if not MarcaIndefinida(ALinha, vPos, vTam) then
    Exit;
  vIni := vPos + vTam;
  while (vIni <= Length(ALinha)) and not (ALinha[vIni] in ['"', '''', '`']) do
    Inc(vIni);
  if vIni > Length(ALinha) then
    Exit;
  vFim := vIni + 1;
  while (vFim <= Length(ALinha)) and not (ALinha[vFim] in ['"', '''']) do
    Inc(vFim);
  Result := Copy(ALinha, vIni + 1, vFim - vIni - 1);
end;

/// The object or source file a line of ld speaks of:
/// '/usr/bin/ld: <path>.o: na função ...' or '<path>.inc:98:(.text...): ...'
function ArquivoDe(const ALinha: string): string;
var
  vTexto: string;
  vPos, vFim, vMelhor, vInt: integer;
  vExt: string;
begin
  Result := '';
  vTexto := ALinha;
  vPos := Pos('ld: ', vTexto);
  if (vPos > 0) and (vPos <= 40) then
    Delete(vTexto, 1, vPos + 3);
  vMelhor := 0;
  for vExt in TStringArray.Create('.o:', '.pas:', '.pp:', '.inc:', '.lpr:') do
  begin
    vFim := Pos(vExt, vTexto);
    if (vFim > 0) and ((vMelhor = 0) or (vFim < vMelhor)) then
      vMelhor := vFim;
  end;
  if vMelhor = 0 then
    Exit;
  vInt := vMelhor;
  while (vInt <= Length(vTexto)) and (vTexto[vInt] <> ':') do
    Inc(vInt);
  Result := Copy(vTexto, 1, vInt - 1);
end;

procedure CulpadosDoLink(ASaida: TStrings; ACatalogo: TCatalogo;
  APacotes, AUnidades, ASimbolos: TStrings);
var
  vLinhas: TStringList;
  vInt, vPac, vUni, vPos: integer;
  vArq, vBase, vSimbolo, vNorm, vNomePasta: string;
  vPacote: TPacote;
  vAcho: string;

  procedure Soma(ALista: TStrings; const AValor: string);
  begin
    if (AValor <> '') and (ALista.IndexOf(AValor) < 0) then
      ALista.Add(AValor);
  end;

begin
  vLinhas := TStringList.Create;
  try
    ReferenciasIndefinidas(ASaida, vLinhas);
    // a linha 'ld: <objeto>: na funcao' nao traz o simbolo: o arquivo vale
    // para as linhas seguintes ate o proximo objeto
    for vInt := 0 to Pred(ASaida.Count) do
    begin
      vSimbolo := SimboloDe(ASaida[vInt]);
      if vSimbolo <> '' then
        Soma(ASimbolos, vSimbolo);
    end;
    for vInt := 0 to Pred(ASaida.Count) do
    begin
      // so as linhas do ld (objeto ou fonte e o simbolo)
      if (Pos('ld: ', ASaida[vInt]) = 0) and (SimboloDe(ASaida[vInt]) = '') then
        Continue;
      vArq := ArquivoDe(ASaida[vInt]);
      if vArq = '' then
        Continue;
      vNorm := StringReplace(vArq, '\', '/', [rfReplaceAll]);
      vBase := ChangeFileExt(ExtractFileName(vNorm), '');
      vAcho := '';
      // 1. compiled/lazarus/<cpu-os>/<pacote>/<unit>.o
      vPos := Pos('/compiled/lazarus/', vNorm);
      if vPos > 0 then
      begin
        vNomePasta := Copy(vNorm, vPos + Length('/compiled/lazarus/'), MaxInt);
        vNomePasta := Copy(vNomePasta, Pos('/', vNomePasta) + 1, MaxInt);
        vNomePasta := Copy(vNomePasta, 1, Pos('/', vNomePasta) - 1);
        if (vNomePasta <> '') and (ACatalogo <> nil) then
        begin
          vPacote := ACatalogo.Buscar(tpLazarus, vNomePasta);
          if vPacote <> nil then
            vAcho := vPacote.Nome;
        end;
      end;
      // 2. a unit: o arquivo, ou o arquivo sem o sufixo '_FPC' de um include
      if (vAcho = '') and (ACatalogo <> nil) then
        for vPac := 0 to Pred(ACatalogo.Count) do
        begin
          vPacote := ACatalogo.Pacotes[vPac];
          if vPacote.Tipo <> tpLazarus then
            Continue;
          for vUni := 0 to Pred(vPacote.Unidades.Count) do
            if SameText(ChangeFileExt(ExtractFileName(vPacote.Unidades[vUni]), ''),
                        vBase) or
               ((Pos('_', vBase) > 0) and
                SameText(ChangeFileExt(ExtractFileName(vPacote.Unidades[vUni]), ''),
                         Copy(vBase, 1, RPos('_', vBase) - 1))) then
            begin
              vAcho := vPacote.Nome;
              Break;
            end;
          if vAcho <> '' then
            Break;
        end;
      if vAcho <> '' then
        Soma(APacotes, vAcho)
      else
        Soma(AUnidades, LowerCase(vBase));
    end;
    // a biblioteca estatica que nao ligou: o pacote cuja unit a pede
    BibliotecasDoLink(ASaida, vLinhas);
    if (vLinhas.Count > 0) and (ACatalogo <> nil) then
      for vPac := 0 to Pred(ACatalogo.Count) do
      begin
        vPacote := ACatalogo.Pacotes[vPac];
        if (vPacote.Tipo = tpLazarus) and
           PedeBiblioteca(ACatalogo.Raiz, vPacote, vLinhas) then
          Soma(APacotes, vPacote.Nome);
      end;
  finally
    vLinhas.Free;
  end;
end;

{ TFalhas }

constructor TFalhas.Create;
begin
  inherited Create;
  FLista := TObjectList.Create(True);
end;

destructor TFalhas.Destroy;
begin
  FLista.Free;
  inherited Destroy;
end;

function TFalhas.GetCount: integer;
begin
  Result := FLista.Count;
end;

function TFalhas.GetItem(AIndex: integer): TFalha;
begin
  Result := TFalha(FLista[AIndex]);
end;

procedure TFalhas.Limpar;
begin
  FLista.Clear;
end;

function TFalhas.Adicionar(const AQuem, ACausa, AAcao, AErro: string): TFalha;
begin
  Result := TFalha.Create;
  Result.Quem := AQuem;
  Result.Causa := ACausa;
  Result.Acao := AAcao;
  Result.Erro := AErro;
  FLista.Add(Result);
end;

function ParteEntre(const ATexto, AInicio, AFim: string): string;
var
  vPos, vFim: integer;
begin
  Result := '';
  vPos := Pos(AInicio, ATexto);
  if vPos = 0 then
    Exit;
  vPos := vPos + Length(AInicio);
  vFim := PosEx(AFim, ATexto, vPos);
  if vFim = 0 then
    Result := Copy(ATexto, vPos, MaxInt)
  else
    Result := Copy(ATexto, vPos, vFim - vPos);
end;

procedure TFalhas.AdicionarCompilacao(const APacote: string; ASaida: TStrings;
  const ADependencias: string);
var
  vErro, vCausa, vAcao, vUnit: string;
begin
  vErro := PrimeiroErroCompilador(ASaida);
  if vErro = '' then
    vErro := Format(emLazbuildSemMensagem, [APacote]);
  vUnit := '';
  if Pos('Can''t find unit', vErro) > 0 then
    vUnit := Trim(ParteEntre(vErro, 'Can''t find unit ', ' '));
  if (Pos('missing executable', vErro) > 0) and (Pos('fpc', LowerCase(vErro)) > 0) then
  begin
    // o lazbuild nao achou o proprio compilador: nada a ver com o pacote
    vCausa := cmFalhaSemCompilador;
    vAcao := cmFalhaAcaoSemCompilador;
  end
  else if vUnit <> '' then
  begin
    vCausa := Format(cmFalhaSemUnit, [vUnit]);
    if ADependencias <> '' then
      vAcao := Format(cmFalhaAcaoSemUnitDep, [ADependencias])
    else
      vAcao := cmFalhaAcaoSemUnit;
  end
  else if ((Pos('Identifier not found', vErro) > 0) or
           (Pos('Illegal qualifier', vErro) > 0) or
           (Pos('Wrong number of parameters', vErro) > 0) or
           (Pos('Incompatible type', vErro) > 0) or
           (Pos('No matching implementation', vErro) > 0) or
           (Pos('Duplicate identifier', vErro) > 0)) and (ADependencias <> '') then
  begin
    vCausa := Format(cmFalhaApiDependencia, [ADependencias]);
    vAcao := Format(cmFalhaAcaoApiDependencia, [ADependencias]);
  end
  else
  begin
    vCausa := cmFalhaCompilador;
    vAcao := cmFalhaAcaoCompilador;
  end;
  Adicionar(Format(cmFalhaPacoteFora, [APacote]), vCausa, vAcao, vErro);
end;

/// 'a, b, c' of the first AMax items, with '...' when there are more
function Resumir(ALista: TStrings; AMax: integer): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 0 to Pred(ALista.Count) do
  begin
    if vInt >= AMax then
    begin
      Result := Result + ', ...';
      Break;
    end;
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + ALista[vInt];
  end;
end;

procedure TFalhas.AdicionarLink(ASaida: TStrings; APacotes, AUnidades: TStrings;
  ARefeito: boolean);
var
  vSimbolos, vLinhas, vBibliotecas: TStringList;
  vCausa, vAcao, vErro, vSimb: string;
  vInt: integer;
begin
  vSimbolos := TStringList.Create;
  vLinhas := TStringList.Create;
  vBibliotecas := TStringList.Create;
  try
    ReferenciasIndefinidas(ASaida, vLinhas);
    BibliotecasDoLink(ASaida, vBibliotecas);
    for vInt := 0 to Pred(vLinhas.Count) do
    begin
      vSimb := SimboloDe(vLinhas[vInt]);
      if (vSimb <> '') and (vSimbolos.IndexOf(vSimb) < 0) then
        vSimbolos.Add(vSimb);
    end;
    // a linha do ld e longa (caminho da fonte): o simbolo e o que importa
    if vSimbolos.Count > 0 then
      vErro := Format(cmFalhaRefSimbolo, [vSimbolos[0], Resumir(AUnidades, 4)])
    else
      vErro := PrimeiroErroCompilador(ASaida);
    if vSimbolos.Count > 0 then
      vCausa := Format(cmFalhaLinkCausa, [Resumir(vSimbolos, 4),
                IfThen(AUnidades.Count > 0, Resumir(AUnidades, 4), cmFalhaLinkSemUnit)])
    else if vBibliotecas.Count > 0 then
      vCausa := Format(cmFalhaLinkCausaBiblioteca, [vBibliotecas[0]])
    else
      vCausa := cmFalhaLinkCausaGenerica;
    // sem a biblioteca, o projeto que usa o pacote tambem nao liga
    if ARefeito and (vBibliotecas.Count > 0) then
      vAcao := Format(cmFalhaLinkAcaoBiblioteca, [Resumir(APacotes, 6)])
    else if ARefeito then
      vAcao := Format(cmFalhaLinkAcaoRefeito, [Resumir(APacotes, 6)])
    else if APacotes.Count > 0 then
      vAcao := Format(cmFalhaLinkAcaoPacotes, [Resumir(APacotes, 6)])
    else
      vAcao := cmFalhaLinkAcao;
    Adicionar(cmFalhaReconstruirIDE, vCausa, vAcao, vErro);
  finally
    vBibliotecas.Free;
    vLinhas.Free;
    vSimbolos.Free;
  end;
end;

procedure TFalhas.AdicionarGenerica(const AQuem: string; ASaida: TStrings;
  const ACausa, AAcao: string);
var
  vErro: string;
begin
  vErro := PrimeiroErroCompilador(ASaida);
  Adicionar(AQuem, ACausa, AAcao, vErro);
end;

function TFalhas.Bloco: string;
var
  vInt: integer;
  vFalha: TFalha;
begin
  Result := '';
  if FLista.Count = 0 then
    Exit;
  Result := cmFalhasTitulo + LineEnding;
  for vInt := 0 to Pred(FLista.Count) do
  begin
    vFalha := Itens[vInt];
    Result := Result + Format(cmFalhaLinha, [vFalha.Quem, vFalha.Causa, vFalha.Acao]) +
              LineEnding;
    if vFalha.Erro <> '' then
      Result := Result + Format(cmFalhaErro, [vFalha.Erro]) + LineEnding;
  end;
end;

initialization
  InitCriticalSection(GSecao);
  GRaizes := TStringList.Create;

finalization
  GRaizes.Free;
  DoneCriticalSection(GSecao);

end.
