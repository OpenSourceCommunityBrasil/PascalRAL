/// Unit that handles base compression definitions used on the package
unit RALCompress;

interface

uses
  {$IFDEF FPC}
    bufstream,
  {$ENDIF}
  Classes, SysUtils, TypInfo,
  RALExceptions, RALErrorCodes, RALTypes, RALStream;

type
  /// Class of a compressor.
  TRALCompressClass = class of TRALCompress;

  /// The content codings RAL knows; each exists only when its unit is linked.
  TRALCompressType = (ctNone, ctDeflate, ctZLib, ctGZip, ctZStd, ctBrotli);
  /// A set of codings.
  TRALCompressTypes = set of TRALCompressType;

  { Compresses or decompresses a body in pieces, as they come, keeping its state
    between them: one per body, used by one thread at a time. What a piece
    produces is written to the output given to Update; a piece may produce
    nothing yet }
  TRALStreamCoder = class
  public
    /// What is still held goes to AOutput: the trailer, or the checks of the end.
    procedure Finish(AOutput: TStream); virtual; abstract;
    /// Codes ASize bytes of ABuffer, writing what comes out to AOutput.
    procedure Update(const ABuffer; ASize: IntegerRAL; AOutput: TStream); virtual; abstract;
  end;

  /// Compression class for PascalRAL
  TRALCompress = class(TPersistent)
  private
    FFormat: TRALCompressType;
  protected
    /// Compresses AInStream into AOutStream in Format.
    procedure InitCompress(AInStream, AOutStream: TStream); virtual; abstract;
    /// Decompresses AInStream, in Format, into AOutStream.
    procedure InitDeCompress(AInStream, AOutStream: TStream); virtual; abstract;
    procedure SetFormat(AValue: TRALCompressType); virtual;
  public
    /// The coding of ATypes this class prefers, or ctNone.
    class function BestCompressFromClass(ATypes : TRALCompressTypes) : TRALCompressType; virtual;
    /// Compresses AStream from its start into a new stream, owned by the caller.
    function Compress(AStream: TStream): TStream; overload;
    /// Compresses a string of bytes.
    function Compress(const AString: StringRAL): StringRAL; overload;
    /// Compresses the file AInFile into AOutFile.
    procedure CompressFile(AInFile, AOutFile: StringRAL);
    { AInStream, from its start, compressed into AOutStream, where AOutStream
      is: nothing but a working buffer of DEFAULTBUFFERSTREAMSIZE in between.
      What EncodeBody uses, writing straight into the body that goes out }
    procedure CompressTo(AInStream, AOutStream: TStream);
    /// The Content-Encoding name of ACompress.
    class function CompressToString(ACompress: TRALCompressType): StringRAL;
    /// The codings this class handles.
    class function CompressTypes : TRALCompressTypes; virtual; abstract;
    { A decompressor of AFormat that takes the body in pieces, or nil when this
      class has none (the base answers nil): the body is then decompressed whole }
    class function CreateStreamDecoder(AFormat: TRALCompressType): TRALStreamCoder; virtual;
    { A compressor of AFormat whose every Update sends out all it was given (a
      flush per piece), or nil when this class has none (the base answers nil) }
    class function CreateStreamEncoder(AFormat: TRALCompressType): TRALStreamCoder; virtual;
    /// Decompresses AStream from its start into a new stream, owned by the caller.
    function Decompress(AStream: TStream): TStream; overload;
    /// Decompresses a string of bytes.
    function Decompress(const AString: StringRAL): StringRAL; overload;
    /// Decompresses the file AInFile into AOutFile.
    procedure DecompressFile(AInFile, AOutFile: StringRAL);
    /// The inverse of CompressTo: AInStream, from its start, into AOutStream
    procedure DecompressTo(AInStream, AOutStream: TStream);
    /// The registered coding to answer an Accept-Encoding value with, or ctNone.
    class function GetBestCompress(const AEncoding: StringRAL): TRALCompressType;
    { The coding of a name as RALSplitCoding hands it back - lowercase, no
      parameters - for a caller that already split the entry. }
    class function NameToCompress(const AName: StringRAL): TRALCompressType;
    /// The coding of a Content-Encoding name, or ctNone.
    class function StringToCompress(const AStr: StringRAL): TRALCompressType;
  published
    /// The coding this instance writes and reads.
    property Format: TRALCompressType read FFormat write SetFormat;
  end;

  /// Registers a compressor for the codings it handles.
  procedure RegisterCompress(ACompress : TRALCompressClass);
  /// Removes the registration of a compressor.
  procedure UnregisterCompress(ACompress : TRALCompressClass);
  { Changes whenever a compressor is registered or leaves: what
    GetBestCompress answers for a header depends on that set, so a value kept
    from it is only good while this stays the same. }
  function CompressRegistration: IntegerRAL;
  /// The compressor of ACompressType, or nil when its unit is not linked.
  function GetCompressClass(ACompressType : TRALCompressType) : TRALCompressClass;
  /// Fills AList with the names of the registered codings.
  procedure GetCompressList(AList : TStrings);
  /// The codings with a registered compressor.
  function GetSuportedCompress : TRALCompressTypes;
  /// The Accept-Encoding value of the registered codings.
  function GetAcceptCompress : StringRAL;
  /// A piecewise decompressor of ACompressType, or nil - see CreateStreamDecoder.
  function RALCreateStreamDecoder(ACompressType: TRALCompressType): TRALStreamCoder;
  /// A piecewise compressor of ACompressType, or nil - see CreateStreamEncoder.
  function RALCreateStreamEncoder(ACompressType: TRALCompressType): TRALStreamCoder;
  { One entry of an Accept-Encoding / Content-Encoding list: 'gzip;q=0.5'
    gives 'gzip' and 0.5. The name comes lowercase; with no q, the quality is 1. }
  procedure RALSplitCoding(const AToken: StringRAL; out AName: StringRAL;
    out AQuality: Double);
  { Raises emDecompressLimit when ACurrent passes RALMaxDecompressedSize (when it
    is not 0); every compressor calls it from its decompression loop. }
  procedure RALCheckDecompressedSize(ACurrent: Int64);
  { Whether a body of AContentType is already compressed, so compressing it
    again gains nothing: images (not SVG), audio, video, zip, gzip, 7z, rar,
    bzip2, xz, zstd, brotli, pdf, woff/woff2. ABuiltIn False skips that list
    and only AExtra counts: its entries are media types ('application/x-foo')
    or prefixes ending in '/' ('model/'). The parameters of the type
    ('; charset=...') are ignored.

    Re-compressing it is not an interoperability problem - Content-Encoding is
    a transport layer every HTTP client removes once, and the JPEG's own
    compression is part of the format nobody touches - it is only CPU, and a
    second buffer the size of the body for nothing }
  function RALIsCompressedType(const AContentType: StringRAL;
    ABuiltIn: boolean = True; AExtra: TStrings = nil): boolean;
  { How big ASource inflates to, when the format says so - gzip carries it in
    its trailer (ISIZE, RFC 1952: the size mod 2^32) - or -1. A HINT for
    sizing the destination once, never trusted: a body may lie, so it is
    refused past what deflate can expand (1032:1) and past
    RALMaxDecompressedSize. Sizing once spares the reallocations a growing
    stream makes, and on FPC the quarter of slack each of them reserves }
  function RALInflatedSizeHint(ASource: TStream; AFormat: TRALCompressType): Int64RAL;

const
  /// The ceiling RALMaxDecompressedSize starts with: 1 GB.
  RALDefaultMaxDecompressedSize = 1073741824;

var
  { Ceiling, in bytes, for what one decompression may produce: a body, a message,
    or all a stream decoder gives (an answer read in pieces counts whole). A 1 MB
    gzip of zeros inflates to 1 GB. One value for the process, server and client
    alike; RALDefaultMaxDecompressedSize unless changed, 0 for no limit. }
  RALMaxDecompressedSize: Int64 = RALDefaultMaxDecompressedSize;

implementation

{ blanks off both ends and ASCII letters in lower case, in a StringRAL: on
  Delphi LowerCase(Trim(...)) over one goes through UTF-16 and allocates twice
  on every request that names a coding. The same string comes back when there
  is nothing to change - the usual case, since codings and media types are
  written in lower case. Bytes above 127 are left as they are, as LowerCase
  leaves them }
function TrimLowerASCII(const AText: StringRAL): StringRAL;
var
  vFirst, vLast, vInt: IntegerRAL;
  vUpper: boolean;
begin
  vFirst := POSINISTR;
  vLast := POSINISTR + Length(AText) - 1;
  while (vFirst <= vLast) and (Ord(AText[vFirst]) <= 32) do
    Inc(vFirst);
  while (vLast >= vFirst) and (Ord(AText[vLast]) <= 32) do
    Dec(vLast);
  vUpper := False;
  for vInt := vFirst to vLast do
    if AText[vInt] in ['A'..'Z'] then
    begin
      vUpper := True;
      Break;
    end;
  if (not vUpper) and (vFirst = POSINISTR) and (vLast = POSINISTR + Length(AText) - 1) then
  begin
    Result := AText;
    Exit;
  end;
  Result := Copy(AText, vFirst, vLast - vFirst + 1);
  if vUpper then
    for vInt := POSINISTR to POSINISTR + Length(Result) - 1 do
      if Result[vInt] in ['A'..'Z'] then
        // a StringRAL element is AnsiChar everywhere; CharRAL is WideChar
        // before Delphi 10.1
        Result[vInt] := AnsiChar(Ord(Result[vInt]) + 32);
end;

function RALInflatedSizeHint(ASource: TStream; AFormat: TRALCompressType): Int64RAL;
var
  vTail: array[0..3] of Byte;
  vPos, vSize: Int64RAL;
begin
  Result := -1;
  if (AFormat <> ctGZip) or (ASource = nil) then
    Exit;
  vSize := ASource.Size;
  { a gzip member is at least 18 bytes: 10 of header, 8 of trailer }
  if vSize < 18 then
    Exit;
  vPos := ASource.Position;
  try
    ASource.Position := vSize - 4;
    ASource.ReadBuffer(vTail, 4);
  finally
    ASource.Position := vPos;
  end;
  { little endian on the wire, whatever the CPU }
  Result := Int64RAL(vTail[0]) or (Int64RAL(vTail[1]) shl 8) or
    (Int64RAL(vTail[2]) shl 16) or (Int64RAL(vTail[3]) shl 24);
  if (Result > vSize * 1032) or
     ((RALMaxDecompressedSize > 0) and (Result > RALMaxDecompressedSize)) then
    Result := -1;
end;

function RALIsCompressedType(const AContentType: StringRAL; ABuiltIn: boolean;
  AExtra: TStrings): boolean;
const
  cTypes: array[0..15] of StringRAL = (
    'application/zip', 'application/x-zip-compressed', 'application/gzip',
    'application/x-gzip', 'application/x-7z-compressed',
    'application/x-rar-compressed', 'application/vnd.rar', 'application/x-bzip2',
    'application/x-xz', 'application/zstd', 'application/pdf', 'font/woff',
    'font/woff2', 'application/font-woff', 'application/x-font-woff',
    'application/x-brotli');
var
  vType, vEntry: StringRAL;
  vInt: IntegerRAL;
begin
  { in StringRAL from start to end, with no conversion to UTF-16 on Delphi:
    the type of every answer goes through here }
  Result := False;
  vInt := Pos(StringRAL(';'), AContentType);
  if vInt > 0 then
    vType := TrimLowerASCII(Copy(AContentType, POSINISTR, vInt - POSINISTR))
  else
    vType := TrimLowerASCII(AContentType);
  if vType = '' then
    Exit;

  if ABuiltIn then
  begin
    if ((Pos(StringRAL('image/'), vType) = 1) and (Pos(StringRAL('svg'), vType) = 0)) or
       (Pos(StringRAL('audio/'), vType) = 1) or (Pos(StringRAL('video/'), vType) = 1) then
    begin
      Result := True;
      Exit;
    end;
    for vInt := Low(cTypes) to High(cTypes) do
      if vType = cTypes[vInt] then
      begin
        Result := True;
        Exit;
      end;
  end;

  if AExtra <> nil then
    for vInt := 0 to AExtra.Count - 1 do
    begin
      vEntry := TrimLowerASCII(StringRAL(AExtra[vInt]));
      if vEntry = '' then
        Continue;
      if (vEntry[POSINISTR + Length(vEntry) - 1] = '/') and (Pos(vEntry, vType) = 1) then
        Result := True
      else if vEntry = vType then
        Result := True;
      if Result then
        Exit;
    end;
end;

procedure RALCheckDecompressedSize(ACurrent: Int64);
begin
  if (RALMaxDecompressedSize > 0) and (ACurrent > RALMaxDecompressedSize) then
    raise ERALException.Create(ecDecompressLimit);
end;

procedure RALSplitCoding(const AToken: StringRAL; out AName: StringRAL;
  out AQuality: Double);
var
  vPos, vCode: integer;
  vParam: StringRAL;
  vValue: Double;
begin
  AQuality := 1;
  vPos := Pos(StringRAL(';'), AToken);
  if vPos = 0 then
  begin
    AName := TrimLowerASCII(AToken);
    Exit;
  end;
  AName := TrimLowerASCII(Copy(AToken, 1, vPos - 1));
  vParam := StringRAL(LowerCase(StringReplace(string(Copy(AToken, vPos + 1, MaxInt)), ' ', '',
    [rfReplaceAll])));
  // q always uses the dot (RFC 9110 12.4.2), so Val and not the locale
  if Copy(vParam, 1, 2) = 'q=' then
  begin
    Val(string(Copy(vParam, 3, MaxInt)), vValue, vCode);
    if vCode = 0 then
      AQuality := vValue;
  end;
end;

const
  /// Preference among codings a client accepts: the highest wins.
  CompressWeight : array[TRALCompressType] of integer = (0, 1, 2, 3, 5, 4);
  /// The Content-Encoding name of each coding.
  CompressNames : array[TRALCompressType] of StringRAL = ('', 'deflate', 'zlib', 'gzip', 'zstd', 'br');

var
  /// The registered coding names, for the design-time listing.
  CompressDefs : TStringList;
  { The class of each type, kept at registration time so that a lookup takes
    no lock; CompressDefs holds the names for the design-time listing }
  CompressClasses : array[TRALCompressType] of TRALCompressClass;
  { bumped by every change to CompressClasses - see CompressRegistration.
    Registration runs in unit initializations and finalizations, one thread }
  CompressGen : IntegerRAL = 1;

function CompressRegistration: IntegerRAL;
begin
  Result := CompressGen;
end;

/// Creates CompressDefs on first use.
procedure CheckCompressDefs;
begin
  if CompressDefs = nil then
  begin
    CompressDefs := TStringList.Create;
    CompressDefs.Sorted := True;
  end;
end;

/// Frees CompressDefs.
procedure DoneCompressDefs;
begin
  FreeAndNil(CompressDefs);
end;

procedure RegisterCompress(ACompress: TRALCompressClass);
var
  vTypes: TRALCompressTypes;
  vType: TRALCompressType;
  vStrType: StringRAL;
begin
  CheckCompressDefs;
  vTypes := ACompress.CompressTypes;
  for vType := Low(TRALCompressType) to High(TRALCompressType) do begin
    vStrType := StringRAL(GetEnumName(TypeInfo(TRALCompressType), Ord(vType)));
    if (vType in vTypes) and (CompressDefs.IndexOfName(string(vStrType)) < 0) then
    begin
      CompressDefs.Add(string(vStrType) + '=' + ACompress.ClassName);
      CompressClasses[vType] := ACompress;
      Inc(CompressGen);
    end;
  end;
end;

procedure UnregisterCompress(ACompress: TRALCompressClass);
var
  vTypes: TRALCompressTypes;
  vType: TRALCompressType;
  vStrType: StringRAL;
  vPos : IntegerRAL;
begin
  CheckCompressDefs;
  vTypes := ACompress.CompressTypes;
  for vType := Low(TRALCompressType) to High(TRALCompressType) do begin
    { only what this class registered: RegisterCompress keeps the first class
      to claim a type, and another one leaving must not take its entry away }
    if (vType in vTypes) and (CompressClasses[vType] = ACompress) then
    begin
      vStrType := StringRAL(GetEnumName(TypeInfo(TRALCompressType), Ord(vType)));
      vPos := CompressDefs.IndexOfName(string(vStrType));
      if vPos >= 0 then
        CompressDefs.Delete(vPos);
      CompressClasses[vType] := nil;
      Inc(CompressGen);
    end;
  end;
end;

function GetCompressClass(ACompressType: TRALCompressType): TRALCompressClass;
begin
  Result := CompressClasses[ACompressType];
end;

function RALCreateStreamDecoder(ACompressType: TRALCompressType): TRALStreamCoder;
var
  vClass: TRALCompressClass;
begin
  Result := nil;
  vClass := GetCompressClass(ACompressType);
  if vClass <> nil then
    Result := vClass.CreateStreamDecoder(ACompressType);
end;

function RALCreateStreamEncoder(ACompressType: TRALCompressType): TRALStreamCoder;
var
  vClass: TRALCompressClass;
begin
  Result := nil;
  vClass := GetCompressClass(ACompressType);
  if vClass <> nil then
    Result := vClass.CreateStreamEncoder(ACompressType);
end;

procedure GetCompressList(AList: TStrings);
var
  vInt : IntegerRAL;
  vStrType : StringRAL;
  vList : TStringList;
begin
  CheckCompressDefs;

  vList := TStringList.Create;
  try
    for vInt := 0 to Pred(CompressDefs.Count) do
      vList.Add(CompressDefs.Names[vInt]);

    vList.Sort;
    AList.Assign(vList);
  finally
    FreeAndNil(vList);
  end;

  vStrType := StringRAL(GetEnumName(TypeInfo(TRALCompressType), Ord(ctNone)));
  AList.Insert(0, string(vStrType));
end;

function GetSuportedCompress: TRALCompressTypes;
var
  vType: TRALCompressType;
begin
  Result := [];
  for vType := Low(TRALCompressType) to High(TRALCompressType) do
    if CompressClasses[vType] <> nil then
      Result := Result + [vType];
end;

function GetAcceptCompress: StringRAL;
var
  vTypes : TRALCompressTypes;
  vType: TRALCompressType;
  vStrTypes: StringRAL;
begin
  vTypes := GetSuportedCompress;

  vStrTypes := '';
  for vType := Low(TRALCompressType) to High(TRALCompressType) do
  begin
    if (vType in vTypes) and (CompressNames[vType] <> '') then
    begin
      if vStrTypes <> '' then
        vStrTypes := vStrTypes + ', ';
      vStrTypes := vStrTypes + CompressNames[vType];
    end;
  end;

  Result := vStrTypes;
end;

{ TRALCompress }

class function TRALCompress.CreateStreamDecoder(AFormat: TRALCompressType): TRALStreamCoder;
begin
  Result := nil;
end;

class function TRALCompress.CreateStreamEncoder(AFormat: TRALCompressType): TRALStreamCoder;
begin
  Result := nil;
end;

procedure TRALCompress.SetFormat(AValue: TRALCompressType);
begin
  FFormat := AValue;
end;

procedure TRALCompress.CompressTo(AInStream, AOutStream: TStream);
begin
  if (AInStream = nil) or (AInStream.Size = 0) then
    Exit;
  AInStream.Position := 0;
  InitCompress(AInStream, AOutStream);
end;

procedure TRALCompress.DecompressTo(AInStream, AOutStream: TStream);
begin
  if (AInStream = nil) or (AInStream.Size = 0) then
    Exit;
  AInStream.Position := 0;
  InitDeCompress(AInStream, AOutStream);
end;

function TRALCompress.Compress(AStream: TStream): TStream;
begin
  Result := TMemoryStream.Create;
  if AStream = nil then
    Exit;

  // start from the beginning whatever the caller left behind (DecodeBody and
  // EncodeBody hand over a stream positioned at the end of a CopyFrom)
  AStream.Position := 0;
  // a compressor that raises (zstd/brotli without their DLL, for one) must
  // not leave the output stream behind with the exception
  try
    InitCompress(AStream, Result);
  except
    FreeAndNil(Result);
    raise;
  end;
end;

function TRALCompress.Compress(const AString: StringRAL): StringRAL;
var
  vStr, vRes: TStream;
begin
  vStr := StringToStream(AString);
  try
    vRes := Compress(vStr);
    try
      Result := StreamToString(vRes);
    finally
      FreeAndNil(vRes);
    end;
  finally
    FreeAndNil(vStr);
  end;
end;

procedure TRALCompress.CompressFile(AInFile, AOutFile: StringRAL);
var
  vInStream: TFileStream;
  vOutStream: TRALBufFileStream;
begin
  vInStream := TFileStream.Create(string(AInFile), fmOpenRead or fmShareDenyWrite);
  vOutStream := TRALBufFileStream.Create(string(AOutFile), fmCreate);
  try
    vInStream.Position := 0;
    InitCompress(vInStream, vOutStream);
  finally
    FreeAndNil(vInStream);
    FreeAndNil(vOutStream);
  end;
end;

function TRALCompress.Decompress(const AString: StringRAL): StringRAL;
var
  vStr, vRes: TStream;
begin
  vStr := StringToStream(AString);
  try
    vRes := Decompress(vStr);
    try
      Result := StreamToString(vRes);
    finally
      FreeAndNil(vRes);
    end;
  finally
    FreeAndNil(vStr);
  end;
end;

function TRALCompress.Decompress(AStream: TStream): TStream;
begin
  Result := TMemoryStream.Create;
  if (AStream = nil) or (AStream.Size = 0) then
    Exit;

  // same reason as Compress: normalise the position instead of trusting it
  AStream.Position := 0;
  try
    InitDeCompress(AStream, Result);
  except
    FreeAndNil(Result);
    raise;
  end;
end;

procedure TRALCompress.DecompressFile(AInFile, AOutFile: StringRAL);
var
  vInStream: TFileStream;
  vOutStream: TRALBufFileStream;
begin
  vInStream := TFileStream.Create(string(AInFile), fmOpenReadWrite);
  vOutStream := TRALBufFileStream.Create(string(AOutFile), fmCreate);
  try
    vInStream.Position := 0;
    InitDeCompress(vInStream, vOutStream);
  finally
    FreeAndNil(vInStream);
    FreeAndNil(vOutStream);
  end;
end;

class function TRALCompress.CompressToString(ACompress: TRALCompressType): StringRAL;
begin
  Result := CompressNames[ACompress];
end;

class function TRALCompress.StringToCompress(const AStr: StringRAL): TRALCompressType;
var
  vName: StringRAL;
  vQuality: Double;
begin
  // a header entry may carry parameters ('gzip;q=1.0'): only the name counts
  RALSplitCoding(AStr, vName, vQuality);
  Result := NameToCompress(vName);
end;

class function TRALCompress.NameToCompress(const AName: StringRAL): TRALCompressType;
begin
  { the name comes split and lowercased, as GetBestCompress and
    HasValidAcceptEncoding have it, so no more conversions per entry }
  if (AName = 'gzip') or (AName = 'x-gzip') then
    Result := ctGZip
  else if AName = 'zlib' then
    Result := ctZLib
  else if AName = 'deflate' then
    Result := ctDeflate
  else if AName = 'zstd' then
    Result := ctZStd
  else if AName = 'br' then
    Result := ctBrotli
  else
    Result := ctNone;
end;

{ The coding an entry with no parameter names - 'gzip', ' br' - read where it
  stands: no Copy, no Trim, no LowerCase, each of them a string and, on Delphi,
  a trip to UTF-16 and back. The same answer NameToCompress gives for
  LowerCase(Trim(entry)): the blanks trimmed are the bytes Trim drops, and only
  'A'..'Z' fold, as LowerCase folds them }
function CodingAt(const AText: StringRAL; AStart, AEnd: IntegerRAL): TRALCompressType;
const
  cNames: array[0..5] of StringRAL = ('gzip', 'x-gzip', 'zlib', 'deflate', 'zstd', 'br');
  cTypes: array[0..5] of TRALCompressType = (ctGZip, ctGZip, ctZLib, ctDeflate,
    ctZStd, ctBrotli);
var
  vInt, vPos, vLen: IntegerRAL;
  vChr: Byte;
  vMatch: boolean;
begin
  Result := ctNone;
  while (AStart <= AEnd) and (Ord(AText[AStart]) <= 32) do
    Inc(AStart);
  while (AEnd >= AStart) and (Ord(AText[AEnd]) <= 32) do
    Dec(AEnd);
  vLen := AEnd - AStart + 1;

  for vInt := Low(cNames) to High(cNames) do
  begin
    if Length(cNames[vInt]) <> vLen then
      Continue;
    vMatch := True;
    for vPos := 0 to vLen - 1 do
    begin
      vChr := Ord(AText[AStart + vPos]);
      if (vChr >= Ord('A')) and (vChr <= Ord('Z')) then
        Inc(vChr, 32);
      if vChr <> Ord(cNames[vInt][POSINISTR + vPos]) then
      begin
        vMatch := False;
        Break;
      end;
    end;
    if vMatch then
    begin
      Result := cTypes[vInt];
      Break;
    end;
  end;
end;

class function TRALCompress.GetBestCompress(const AEncoding: StringRAL): TRALCompressType;
var
  vInt, vIni, vHigh: IntegerRAL;
  vName: StringRAL;
  vQuality: Double;
  vClass: TRALCompressClass;
  vTypes: TRALCompressTypes;
  vType, vRegType: TRALCompressType;
  vMax: integer;
  vParams: boolean;
begin
  Result := ctNone;

  { split on the comma straight over the StringRAL, with no list and no
    conversion to UTF-16 on Delphi; an empty run is skipped (ctNone is the
    neutral element of BestCompressFromClass). An entry with no ';' - what
    browsers send - is read in place (CodingAt); only one with parameters is
    cut out and goes through RALSplitCoding, which reads its q }
  vTypes := [];
  vHigh := RALHighStr(AEncoding);
  vIni := POSINISTR;
  vInt := POSINISTR;
  vParams := False;
  while vInt <= vHigh + 1 do
  begin
    if (vInt > vHigh) or (AEncoding[vInt] = ',') then
    begin
      if vInt > vIni then
      begin
        if not vParams then
          vTypes := vTypes + [CodingAt(AEncoding, vIni, vInt - 1)]
        else
        begin
          // q=0 means "not this one" (RFC 9110 12.5.3)
          RALSplitCoding(Copy(AEncoding, vIni, vInt - vIni), vName, vQuality);
          if vQuality > 0 then
            vTypes := vTypes + [NameToCompress(vName)];
        end;
      end;
      vIni := vInt + 1;
      vParams := False;
    end
    else if AEncoding[vInt] = ';' then
      vParams := True;
    Inc(vInt);
  end;

  // through the class array, which takes no lock
  vMax := -1;
  for vRegType := Low(TRALCompressType) to High(TRALCompressType) do
  begin
    vClass := CompressClasses[vRegType];
    if vClass = nil then
      Continue;
    vType := vClass.BestCompressFromClass(vTypes);
    if CompressWeight[vType] > vMax then
    begin
      vMax := CompressWeight[vType];
      Result := vType;
    end;
  end;
end;

class function TRALCompress.BestCompressFromClass(ATypes: TRALCompressTypes): TRALCompressType;
begin
  Result := ctNone;
end;

initialization

finalization
  DoneCompressDefs;

end.
