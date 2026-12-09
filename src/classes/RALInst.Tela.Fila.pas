/// Lines for a TMemo written from a background thread. The worker never
/// touches the control: the line goes into a locked list and a Queue call in
/// the main thread moves the pending ones (in a batch) into the memo.
unit RALInst.Tela.Fila;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, StdCtrls;

/// Adds a line to the memo from any thread
procedure LinhaNoMemo(AMemo: TMemo; const ALinha: string);
/// Main thread: writes into the memo what the worker queued so far
procedure DrenarLinhas;
/// Main thread: forgets the lines kept out of the memo (call with the memo's Clear)
procedure LimparRuido(AMemo: TMemo);
/// Main thread: how many lines were kept out of the memo (compiler hints and
/// notes: RALInst.Falhas.LinhaRuido) and only go to the log file
function TotalRuido(AMemo: TMemo): integer;
/// Main thread: the memo's lines with the ones kept out put back in their
/// places: what goes to the log file
procedure LinhasCompletas(AMemo: TMemo; ADestino: TStrings);

implementation

uses
  RALInst.Falhas;

type
  TPendente = record
    Memo: TMemo;
    Linha: string;
  end;

var
  /// Lines kept out of the memo and the memo's line count when each came
  /// (main thread only)
  GRuido: TStringList;
  GRuidoMemo: TMemo;
  GSecao: TRTLCriticalSection;
  GFila: array of TPendente;
  GAgendado: boolean = False;
  GAjudante: TObject;

type
  TAjudante = class
    procedure Drenar;
  end;

procedure Acrescentar(AMemo: TMemo; const ALinha: string);
begin
  if LinhaRuido(ALinha) then
  begin
    if GRuidoMemo <> AMemo then
    begin
      GRuido.Clear;
      GRuidoMemo := AMemo;
    end;
    GRuido.AddObject(ALinha, TObject(PtrInt(AMemo.Lines.Count)));
  end
  else
    AMemo.Lines.Add(ALinha);
end;

procedure LimparRuido(AMemo: TMemo);
begin
  if GRuidoMemo = AMemo then
    GRuido.Clear;
end;

function TotalRuido(AMemo: TMemo): integer;
begin
  if GRuidoMemo = AMemo then
    Result := GRuido.Count
  else
    Result := 0;
end;

procedure LinhasCompletas(AMemo: TMemo; ADestino: TStrings);
var
  vInt, vLinha: integer;
begin
  ADestino.Clear;
  vInt := 0;
  if GRuidoMemo <> AMemo then
  begin
    ADestino.AddStrings(AMemo.Lines);
    Exit;
  end;
  for vLinha := 0 to AMemo.Lines.Count do
  begin
    while (vInt < GRuido.Count) and (PtrInt(GRuido.Objects[vInt]) <= vLinha) do
    begin
      ADestino.Add(GRuido[vInt]);
      Inc(vInt);
    end;
    if vLinha < AMemo.Lines.Count then
      ADestino.Add(AMemo.Lines[vLinha]);
  end;
end;

procedure DrenarLinhas;
var
  vLote: array of TPendente;
  vInt: integer;
  vMemo: TMemo;
begin
  EnterCriticalSection(GSecao);
  try
    vLote := GFila;
    GFila := nil;
    GAgendado := False;
  finally
    LeaveCriticalSection(GSecao);
  end;
  vMemo := nil;
  for vInt := 0 to High(vLote) do
  begin
    if vLote[vInt].Memo <> vMemo then
    begin
      if vMemo <> nil then
        vMemo.Lines.EndUpdate;
      vMemo := vLote[vInt].Memo;
      vMemo.Lines.BeginUpdate;
    end;
    Acrescentar(vMemo, vLote[vInt].Linha);
  end;
  if vMemo <> nil then
  begin
    vMemo.Lines.EndUpdate;
    // acompanha o fim do log
    vMemo.SelStart := Length(vMemo.Text);
    vMemo.SelLength := 0;
  end;
end;

procedure TAjudante.Drenar;
begin
  DrenarLinhas;
end;

procedure LinhaNoMemo(AMemo: TMemo; const ALinha: string);
var
  vAgendar: boolean;
begin
  if AMemo = nil then
    Exit;
  if GetCurrentThreadID = MainThreadID then
  begin
    // o que a thread ja enfileirou vem antes
    DrenarLinhas;
    Acrescentar(AMemo, ALinha);
    Exit;
  end;
  EnterCriticalSection(GSecao);
  try
    SetLength(GFila, Length(GFila) + 1);
    GFila[High(GFila)].Memo := AMemo;
    GFila[High(GFila)].Linha := ALinha;
    vAgendar := not GAgendado;
    GAgendado := True;
  finally
    LeaveCriticalSection(GSecao);
  end;
  if vAgendar then
    TThread.Queue(nil, @TAjudante(GAjudante).Drenar);
end;

initialization
  InitCriticalSection(GSecao);
  GRuido := TStringList.Create;
  GAjudante := TAjudante.Create;

finalization
  GAjudante.Free;
  GRuido.Free;
  DoneCriticalSection(GSecao);

end.
