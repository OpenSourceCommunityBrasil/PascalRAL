/// The description of each RAL package comes from its .lpk/.dpk, always in
/// English; this unit gives it in the language of the screen. The table is the
/// RCDATA DESCRICOES (manifesto/descricoes.json): { "<original>": { "pt-BR": "...",
/// "es-ES": "..." } }. A descricoes.json beside the executable adds to it or
/// replaces entries. A text that is not in the table stays as it came.
unit RALInst.Descricoes;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

/// The description in the language the installer is showing (the English
/// original for en-US or for a text the table does not know)
function DescricaoLocalizada(const AOriginal: string): string;

implementation

uses
  {$IFDEF MSWINDOWS} Windows, {$ENDIF}
  fpjson, jsonparser,
  RALInst.Traducao;

const
  RecursoDados = PChar(10);

var
  GTabela: TJSONObject = nil;

procedure Mesclar(const ATexto: string);
var
  vDados: TJSONData;
  vObj: TJSONObject;
  vInt: integer;
begin
  try
    vDados := GetJSON(ATexto);
  except
    Exit;
  end;
  try
    if not (vDados is TJSONObject) then
      Exit;
    vObj := TJSONObject(vDados);
    for vInt := 0 to Pred(vObj.Count) do
      if vObj.Items[vInt] is TJSONObject then
        GTabela.Elements[vObj.Names[vInt]] := vObj.Items[vInt].Clone;
  finally
    vDados.Free;
  end;
end;

procedure CarregarTabela;
var
  vStream: TResourceStream;
  vTexto: TStringList;
  vArquivo: string;
begin
  GTabela := TJSONObject.Create;
  vTexto := TStringList.Create;
  try
    if FindResource(HINSTANCE, 'DESCRICOES', RecursoDados) <> 0 then
    begin
      vStream := TResourceStream.Create(HINSTANCE, 'DESCRICOES', RecursoDados);
      try
        vTexto.LoadFromStream(vStream);
        Mesclar(vTexto.Text);
      finally
        vStream.Free;
      end;
    end;
    vArquivo := ExtractFilePath(ParamStr(0)) + 'descricoes.json';
    if FileExists(vArquivo) then
    begin
      vTexto.LoadFromFile(vArquivo);
      Mesclar(vTexto.Text);
    end;
  finally
    vTexto.Free;
  end;
end;

function DescricaoLocalizada(const AOriginal: string): string;
var
  vItem: TJSONObject;
begin
  Result := AOriginal;
  if (AOriginal = '') or SameText(IdiomaAtual, 'en-US') then
    Exit;
  if GTabela = nil then
    CarregarTabela;
  vItem := GTabela.Find(AOriginal, jtObject) as TJSONObject;
  if vItem <> nil then
    Result := vItem.Get(IdiomaAtual, AOriginal);
end;

finalization
  FreeAndNil(GTabela);

end.
