/// The DLLs (and .bpl files) a Windows module imports, read from the file: no
/// module is loaded. F23 uses it to know which packages of a Delphi depend on
/// the Indy that comes with the IDE.
unit RALInst.ImportsPE;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

/// Names of the modules AArquivo imports (32 and 64 bits); False when it is not
/// a valid executable module
function ImportsDoModulo(const AArquivo: string; AImports: TStrings): boolean;
/// Does the module reach one of the .bpl files of AAlvos, by itself or through
/// the modules it imports? A module is looked for in its own folder and then in
/// APastas. AVisitados keeps what is already known (file name=0|1) between calls
function DependeDe(const AArquivo: string; AAlvos, APastas, AVisitados: TStrings): boolean;

implementation

uses
  bufstream;

const
  AssinaturaMZ = $5A4D;
  AssinaturaPE = $00004550;
  Magico64 = $020B;
  TamanhoImport = 20;
  // um modulo de verdade fica longe destes limites; um arquivo estragado nao
  // prende a leitura
  MaximoImports = 4096;
  MaximoNome = 260;

function ImportsDoModulo(const AArquivo: string; AImports: TStrings): boolean;
var
  vArq: TFileStream;
  vSecoes: array of record
    Endereco, Tamanho, Posicao: longword;
  end;

  function Ler32(APosicao: int64): longword;
  begin
    vArq.Position := APosicao;
    Result := LEtoN(vArq.ReadDWord);
  end;

  function Ler16(APosicao: int64): word;
  begin
    vArq.Position := APosicao;
    Result := LEtoN(vArq.ReadWord);
  end;

  // endereco na memoria -> posicao no arquivo; -1 = em secao nenhuma
  function NoArquivo(AEndereco: longword): int64;
  var
    vInt: integer;
  begin
    Result := -1;
    for vInt := 0 to High(vSecoes) do
      if (AEndereco >= vSecoes[vInt].Endereco) and
         (AEndereco - vSecoes[vInt].Endereco < vSecoes[vInt].Tamanho) then
        Exit(int64(AEndereco) - vSecoes[vInt].Endereco + vSecoes[vInt].Posicao);
  end;

  function LerNome(APosicao: int64): string;
  var
    vByte: byte;
  begin
    Result := '';
    vArq.Position := APosicao;
    while Length(Result) < MaximoNome do
    begin
      vByte := vArq.ReadByte;
      if vByte = 0 then
        Break;
      Result := Result + Chr(vByte);
    end;
  end;

var
  vPE, vOpcional, vTabela, vPos, vNome: int64;
  vLidos: TStringList;
  vInt: integer;
  vEndereco: longword;
begin
  Result := False;
  AImports.Clear;
  if not FileExists(AArquivo) then
    Exit;
  // o Delphi escreve uma entrada por unit usada: o mesmo .bpl volta dezenas de vezes
  vLidos := TStringList.Create;
  try
    vLidos.Sorted := True;
    vLidos.Duplicates := dupIgnore;
    vArq := TBufferedFileStream.Create(AArquivo, fmOpenRead or fmShareDenyNone);
    try
      if Ler16(0) <> AssinaturaMZ then
        Exit;
      vPE := Ler32($3C);
      if Ler32(vPE) <> AssinaturaPE then
        Exit;
      vOpcional := vPE + 24;
      vTabela := vOpcional + Ler16(vPE + 20);
      vSecoes := nil;
      SetLength(vSecoes, Ler16(vPE + 6));
      for vInt := 0 to High(vSecoes) do
      begin
        vPos := vTabela + vInt * 40;
        vSecoes[vInt].Endereco := Ler32(vPos + 12);
        vSecoes[vInt].Tamanho := Ler32(vPos + 16);
        vSecoes[vInt].Posicao := Ler32(vPos + 20);
      end;
      // a segunda entrada do diretorio de dados e a tabela de imports
      if Ler16(vOpcional) = Magico64 then
        vEndereco := Ler32(vOpcional + 112 + 8)
      else
        vEndereco := Ler32(vOpcional + 96 + 8);
      Result := True;
      if vEndereco = 0 then
        Exit;
      vPos := NoArquivo(vEndereco);
      vInt := 0;
      while (vPos >= 0) and (vInt < MaximoImports) do
      begin
        vEndereco := Ler32(vPos + vInt * TamanhoImport + 12);
        if vEndereco = 0 then
          Break;
        vNome := NoArquivo(vEndereco);
        if vNome >= 0 then
          vLidos.Add(LerNome(vNome));
        Inc(vInt);
      end;
    finally
      vArq.Free;
      AImports.Assign(vLidos);
    end;
  except
    // arquivo cortado ou em uso: nao se sabe do que ele depende
    on E: EStreamError do
      Result := False;
  end;
  vLidos.Free;
end;

function DependeDe(const AArquivo: string; AAlvos, APastas, AVisitados: TStrings): boolean;
var
  vImports: TStringList;
  vNome, vImport, vPasta, vCaminho: string;
begin
  vNome := LowerCase(ExtractFileName(AArquivo));
  if AVisitados.IndexOfName(vNome) >= 0 then
    Exit(AVisitados.Values[vNome] = '1');
  Result := False;
  // antes de descer: dois modulos que se importam nao prendem a busca
  AVisitados.Values[vNome] := '0';
  vImports := TStringList.Create;
  try
    ImportsDoModulo(AArquivo, vImports);
    for vImport in vImports do
      if AAlvos.IndexOf(vImport) >= 0 then
        Result := True;
    if not Result then
      for vImport in vImports do
      begin
        if not SameText(ExtractFileExt(vImport), '.bpl') then
          Continue;
        if AVisitados.IndexOfName(LowerCase(vImport)) >= 0 then
        begin
          if AVisitados.Values[LowerCase(vImport)] = '1' then
            Result := True;
          Continue;
        end;
        vCaminho := ExtractFilePath(AArquivo) + vImport;
        for vPasta in APastas do
          if not FileExists(vCaminho) then
            vCaminho := IncludeTrailingPathDelimiter(vPasta) + vImport;
        if FileExists(vCaminho) and DependeDe(vCaminho, AAlvos, APastas, AVisitados) then
        begin
          Result := True;
          Break;
        end;
      end;
  finally
    vImports.Free;
  end;
  if Result then
    AVisitados.Values[vNome] := '1';
end;

end.
