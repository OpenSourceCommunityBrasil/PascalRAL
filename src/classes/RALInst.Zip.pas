/// The zip of a GitHub version in two roles: catalog source without extracting
/// anything, for the choice screens, and extraction source into the chosen
/// folder, at run time. Every GitHub zip has a top folder ('PascalRAL-1.1/'),
/// which is dropped in both cases.
unit RALInst.Zip;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Zipper,
  RALInst.Catalogo, RALInst.Processo;

type
  /// Catalog source read straight from a zip file.
  TOrigemZip = class(TOrigemArquivos)
  private
    FArquivo: string;
    FCommit: string;
    FDescricao: string;
    /// Relative path (no top folder, with '/'), sorted; the object is its
    /// TFullZipFileEntry of FZip
    FEntradas: TStringList;
    /// The central directory, read once: every Ler goes straight to its entry
    /// (a version with a folder per Delphi has thousands of them)
    FZip: TUnZipper;
  public
    /// Raises an exception when the file is not a readable zip
    constructor Create(const AArquivo, ADescricao: string);
    destructor Destroy; override;
    /// A GitHub zip has no submodules: they are downloaded apart
    function BaixaSubmodulos: boolean; override;
    function Descricao: string; override;
    function Existe(const ACaminho: string): boolean; override;
    function Ler(const ACaminho: string): string; override;
    procedure Listar(const APasta: string; ALista: TStrings); override;
    function Localizar(const ACaminho: string): string; override;

    property Arquivo: string read FArquivo;
    /// Commit of the zipball (GitHub writes it in the zip comment); '' if none
    property Commit: string read FCommit;
  end;

/// Comment of a zip file ('' when there is none or it is not a zip)
function ComentarioZip(const AArquivo: string): string;
/// Extracts dropping the first ARetirarNiveis folders of every entry (1 = the
/// top folder of a GitHub zip); refuses entries that leave the destination
/// ('..', absolute paths)
function ExtrairZip(const AArquivo, ADestino: string; out AErro: string;
  ARetirarNiveis: integer = 1): boolean;

implementation

uses
  zstream,
  RALInst.Mensagens;

function SemPastaDeTopo(const ANome: string): string;
var
  vPos: integer;
begin
  Result := StringReplace(ANome, '\', '/', [rfReplaceAll]);
  vPos := Pos('/', Result);
  if vPos > 0 then
    Result := Copy(Result, vPos + 1, MaxInt)
  else
    Result := '';
end;

function CaminhoSeguro(const ARelativo: string): boolean;
begin
  Result := (ARelativo <> '') and (Pos('..', ARelativo) = 0) and
            (ARelativo[1] <> '/') and (Pos(':', ARelativo) = 0);
end;

function ComentarioZip(const AArquivo: string): string;
var
  vArq: TFileStream;
  vBuf: array of byte;
  vTam, vInt, vLen: integer;
begin
  Result := '';
  if not FileExists(AArquivo) then
    Exit;
  vArq := TFileStream.Create(AArquivo, fmOpenRead or fmShareDenyWrite);
  try
    // o registro final do zip (assinatura PK 05 06) fica nos ultimos 22
    // bytes mais o comentario, que tem no maximo 64 KB
    vTam := vArq.Size;
    if vTam > 65535 + 22 then
      vTam := 65535 + 22;
    SetLength(vBuf, vTam);
    vArq.Position := vArq.Size - vTam;
    vArq.ReadBuffer(vBuf[0], vTam);
    for vInt := vTam - 22 downto 0 do
      if (vBuf[vInt] = $50) and (vBuf[vInt + 1] = $4B) and
         (vBuf[vInt + 2] = $05) and (vBuf[vInt + 3] = $06) then
      begin
        vLen := vBuf[vInt + 20] or (vBuf[vInt + 21] shl 8);
        if vInt + 22 + vLen <= vTam then
          SetString(Result, PChar(@vBuf[vInt + 22]), vLen);
        Break;
      end;
  finally
    vArq.Free;
  end;
  Result := Trim(Result);
end;

type
  TExtrator = class
  public
    Destino: string;
    Erro: string;
    Niveis: integer;
    procedure CriarStream(Sender: TObject; var AStream: TStream;
      AItem: TFullZipFileEntry);
    procedure FecharStream(Sender: TObject; var AStream: TStream;
      AItem: TFullZipFileEntry);
  end;

procedure TExtrator.CriarStream(Sender: TObject; var AStream: TStream;
  AItem: TFullZipFileEntry);
var
  vRel, vArquivo: string;
  vNivel: integer;
begin
  AStream := nil;
  vRel := StringReplace(AItem.ArchiveFileName, '\', '/', [rfReplaceAll]);
  for vNivel := 1 to Niveis do
    vRel := SemPastaDeTopo(vRel);
  if vRel = '' then
    Exit;
  if not CaminhoSeguro(vRel) then
  begin
    Erro := Format(wmZipEntradaSuspeita, [AItem.ArchiveFileName]);
    Exit;
  end;
  vArquivo := Destino + StringReplace(vRel, '/', PathDelim, [rfReplaceAll]);
  if AItem.IsDirectory then
    CriarPastas(vArquivo)
  else
  begin
    CriarPastas(ExtractFilePath(vArquivo));
    AStream := TFileStream.Create(CaminhoLongo(vArquivo), fmCreate);
  end;
end;

procedure TExtrator.FecharStream(Sender: TObject; var AStream: TStream;
  AItem: TFullZipFileEntry);
begin
  FreeAndNil(AStream);
end;

function ExtrairZip(const AArquivo, ADestino: string; out AErro: string;
  ARetirarNiveis: integer): boolean;
var
  vZip: TUnZipper;
  vExt: TExtrator;
begin
  Result := False;
  AErro := '';
  vZip := TUnZipper.Create;
  vExt := TExtrator.Create;
  try
    vExt.Niveis := ARetirarNiveis;
    vExt.Destino := IncludeTrailingPathDelimiter(ADestino);
    ForceDirectories(vExt.Destino);
    vZip.FileName := AArquivo;
    vZip.OnCreateStream := @vExt.CriarStream;
    vZip.OnDoneStream := @vExt.FecharStream;
    try
      vZip.UnZipAllFiles;
      Result := True;
      AErro := vExt.Erro;
    except
      on E: Exception do
        AErro := Format(emZipExtrair, [ExtractFileName(AArquivo), E.Message]);
    end;
  finally
    vExt.Free;
    vZip.Free;
  end;
end;

type
  // HdrPos (onde a entrada comeca no zip) e protected em TZipFileEntry
  TEntradaZip = class(TFullZipFileEntry);

{ TOrigemZip }

constructor TOrigemZip.Create(const AArquivo, ADescricao: string);
var
  vInt: integer;
  vRel: string;
begin
  inherited Create;
  FArquivo := AArquivo;
  FDescricao := ADescricao;
  FEntradas := TStringList.Create;
  FEntradas.CaseSensitive := False;
  FEntradas.Sorted := True;
  FEntradas.Duplicates := dupIgnore;

  FZip := TUnZipper.Create;
  FZip.FileName := AArquivo;
  FZip.Examine;
  for vInt := 0 to Pred(FZip.Entries.Count) do
    if not FZip.Entries[vInt].IsDirectory then
    begin
      vRel := SemPastaDeTopo(FZip.Entries[vInt].ArchiveFileName);
      if vRel <> '' then
        FEntradas.AddObject(vRel, FZip.Entries[vInt]);
    end;
  FCommit := ComentarioZip(AArquivo);
end;

destructor TOrigemZip.Destroy;
begin
  FEntradas.Free;
  FZip.Free;
  inherited Destroy;
end;

function TOrigemZip.Descricao: string;
begin
  Result := FDescricao;
end;

procedure TOrigemZip.Listar(const APasta: string; ALista: TStrings);
var
  vPasta: string;
  vInt: integer;
begin
  vPasta := StringReplace(APasta, '\', '/', [rfReplaceAll]);
  if (vPasta <> '') and (vPasta[Length(vPasta)] <> '/') then
    vPasta := vPasta + '/';
  for vInt := 0 to Pred(FEntradas.Count) do
    if (vPasta = '') or
       SameText(Copy(FEntradas[vInt], 1, Length(vPasta)), vPasta) then
      ALista.Add(FEntradas[vInt]);
end;

function TOrigemZip.Existe(const ACaminho: string): boolean;
begin
  Result := FEntradas.IndexOf(StringReplace(ACaminho, '\', '/', [rfReplaceAll])) >= 0;
end;

function TOrigemZip.Ler(const ACaminho: string): string;
const
  // cabecalho local de uma entrada: assinatura, ..., metodo (8), ..., tamanho
  // do nome (26) e do campo extra (28); os dados vem depois dos dois
  TAMANHO_CABECALHO = 30;
var
  vIdx: integer;
  vEntrada: TFullZipFileEntry;
  vArq: TFileStream;
  vCabecalho: array[0..TAMANHO_CABECALHO - 1] of byte;
  vInflar: TDecompressionStream;
  vMetodo: word;
  vDados: RawByteString;
  vTexto: TStringList;
begin
  vIdx := FEntradas.IndexOf(StringReplace(ACaminho, '\', '/', [rfReplaceAll]));
  if vIdx < 0 then
    raise EFileNotFoundException.CreateFmt(emZipNaoExiste, [ACaminho, FDescricao]);

  vEntrada := TFullZipFileEntry(FEntradas.Objects[vIdx]);
  vDados := '';
  SetLength(vDados, vEntrada.Size);
  vArq := TFileStream.Create(FArquivo, fmOpenRead or fmShareDenyNone);
  try
    vArq.Position := TEntradaZip(vEntrada).HdrPos;
    vArq.ReadBuffer(vCabecalho[0], TAMANHO_CABECALHO);
    vMetodo := vCabecalho[8] or (vCabecalho[9] shl 8);
    if (vCabecalho[0] <> $50) or (vCabecalho[1] <> $4B) or not (vMetodo in [0, 8]) then
      raise EFileNotFoundException.CreateFmt(emZipNaoLido, [ACaminho, FDescricao]);
    vArq.Seek((vCabecalho[26] or (vCabecalho[27] shl 8)) +
              (vCabecalho[28] or (vCabecalho[29] shl 8)), soCurrent);
    if vDados <> '' then
      if vMetodo = 0 then
        vArq.ReadBuffer(vDados[1], Length(vDados))
      else
      begin
        vInflar := TDecompressionStream.Create(vArq, True);
        try
          vInflar.ReadBuffer(vDados[1], Length(vDados));
        finally
          vInflar.Free;
        end;
      end;
  finally
    vArq.Free;
  end;

  if Copy(vDados, 1, 3) = #$EF#$BB#$BF then
    Delete(vDados, 1, 3);
  // as quebras de linha do sistema, como as de um arquivo lido do disco
  vTexto := TStringList.Create;
  try
    vTexto.Text := vDados;
    Result := vTexto.Text;
  finally
    vTexto.Free;
  end;
end;

function TOrigemZip.Localizar(const ACaminho: string): string;
begin
  Result := FDescricao + ':' + ACaminho;
end;

function TOrigemZip.BaixaSubmodulos: boolean;
begin
  Result := True;
end;

end.
