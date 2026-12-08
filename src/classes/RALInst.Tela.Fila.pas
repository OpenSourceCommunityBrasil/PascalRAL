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

implementation

type
  TPendente = record
    Memo: TMemo;
    Linha: string;
  end;

var
  GSecao: TRTLCriticalSection;
  GFila: array of TPendente;
  GAgendado: boolean = False;
  GAjudante: TObject;

type
  TAjudante = class
    procedure Drenar;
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
    vMemo.Lines.Add(vLote[vInt].Linha);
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
    AMemo.Lines.Add(ALinha);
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
  GAjudante := TAjudante.Create;

finalization
  GAjudante.Free;
  DoneCriticalSection(GSecao);

end.
