/// Hexadecimal encoding and decoding of strings, bytes and streams.
unit RALHexadecimal;

interface

uses
  Classes, SysUtils,
  RALExceptions, RALErrorCodes, RALTypes, RALStream, RALConsts, RALTools;

type

  /// Hexadecimal encoding and decoding.
  TRALHexadecimal = class
  protected
    { Decodes AInputLen hex characters (either case) at AInput into AOutput;
      returns the bytes written. Raises for any other character or an odd count. }
    class function DecodeHex(AInput, AOutput: PByte; AInputLen: integer): integer;
    /// Encodes AInputLen bytes at AInput into AOutput; returns the characters written.
    class function EncodeHex(AInput, AOutput: PByte; AInputLen: integer): integer;
  public
    /// Decodes hex text.
    class function Decode(const AValue: StringRAL): StringRAL; overload;
    /// Decodes hex bytes.
    class function Decode(AValue: TBytes): StringRAL; overload;
    /// Decodes a hex stream.
    class function Decode(AValue: TStream): StringRAL; overload;
    /// Decodes hex text into bytes.
    class function DecodeAsBytes(const AValue: StringRAL): TBytes; overload;
    /// Decodes a hex stream into bytes.
    class function DecodeAsBytes(AValue: TStream): TBytes; overload;
    /// Decodes a hex stream into a new one, owned by the caller.
    class function DecodeAsStream(AValue: TStream): TStream; overload;
    /// Decodes hex text into a new stream, owned by the caller.
    class function DecodeAsStream(AValue: StringRAL): TStream; overload;
    /// Encodes a string (raw bytes with ABinary, else UTF-8).
    class function Encode(const AValue: StringRAL; ABinary : boolean = false): StringRAL; overload;
    /// Encodes bytes.
    class function Encode(AValue: TBytes): StringRAL; overload;
    /// Encodes a stream.
    class function Encode(AValue: TStream): StringRAL; overload;
    /// Encodes a string into hex bytes.
    class function EncodeAsBytes(const AValue: StringRAL): TBytes; overload;
    /// Encodes a stream into hex bytes.
    class function EncodeAsBytes(AValue: TStream): TBytes; overload;
    /// Encodes a stream into a new one, owned by the caller.
    class function EncodeAsStream(AValue: TStream): TStream; overload;
  end;

implementation

{ TRALHexadecimal }

class function TRALHexadecimal.Decode(const AValue: StringRAL): StringRAL;
var
  vStream : TStream;
begin
  if AValue = '' then
    raise ERALException.Create(ecHMACEmptyText);

  vStream := StringToStream(AValue);
  try
    Result := Decode(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.Decode(AValue: TBytes): StringRAL;
var
  vStream : TStream;
begin
  vStream := BytesToStream(AValue);
  try
    Result := Decode(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.Decode(AValue: TStream): StringRAL;
var
  vStream : TStream;
begin
  vStream := DecodeAsStream(AValue);
  try
    Result := StreamToString(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.DecodeAsBytes(AValue: TStream): TBytes;
var
  vStream : TStream;
begin
  vStream := DecodeAsStream(AValue);
  try
    Result := StreamToBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.DecodeAsBytes(const AValue: StringRAL): TBytes;
var
  vStream : TStream;
begin
  vStream := StringToStream(AValue);
  try
    Result := DecodeAsBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.DecodeAsStream(AValue: TStream): TStream;
var
  vInBuf: array of Byte;
  vOutBuf: array of Byte;
  vBytesRead, vBytesWrite, vStart, vCount: Integer;
  vPending: Integer;
begin
  AValue.Position := 0;

  { slot 0 of the input holds a digit left over from the piece before: a read
    may end between the two digits of a byte, whatever kind of stream it is }
  SetLength(vInBuf, RALWorkBufferSize(AValue) + 1);
  SetLength(vOutBuf, Length(vInBuf) div 2 + 1);
  vPending := -1;

  Result := TMemoryStream.Create;
  try
    Result.Size := AValue.Size div 2;
    repeat
      vBytesRead := AValue.Read(vInBuf[1], Length(vInBuf) - 1);
      if vBytesRead <= 0 then
        Break;
      vStart := 1;
      vCount := vBytesRead;
      if vPending >= 0 then
      begin
        vInBuf[0] := vPending;
        vStart := 0;
        Inc(vCount);
        vPending := -1;
      end;
      if Odd(vCount) then
      begin
        vPending := vInBuf[vStart + vCount - 1];
        Dec(vCount);
      end;
      vBytesWrite := DecodeHex(@vInBuf[vStart], @vOutBuf[0], vCount);
      if vBytesWrite > 0 then
        Result.WriteBuffer(vOutBuf[0], vBytesWrite);
    until False;
    // a digit with no partner: the text was cut
    if vPending >= 0 then
      raise ERALException.Create(ecHexInvalidLength);
    Result.Size := Result.Position;
    Result.Position := 0;
  except
    Result.Free;
    raise;
  end;
end;

class function TRALHexadecimal.DecodeAsStream(AValue: StringRAL): TStream;
var
  vStream : TStream;
begin
  if AValue = '' then
    raise ERALException.Create(ecHMACEmptyText);

  vStream := StringToStream(AValue);
  try
    Result := DecodeAsStream(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.DecodeHex(AInput, AOutput: PByte;
  AInputLen: integer): integer;

  { the value of the digit at AInput, either case; raises for any other byte }
  function Digit: Byte;
  begin
    case AInput^ of
      Ord('0')..Ord('9'):
        Result := AInput^ - Ord('0');
      Ord('a')..Ord('f'):
        Result := AInput^ - Ord('a') + 10;
      Ord('A')..Ord('F'):
        Result := AInput^ - Ord('A') + 10;
    else
      raise ERALException.Create(ecHexInvalidText);
    end;
    Inc(AInput);
  end;

begin
  if Odd(AInputLen) then
    raise ERALException.Create(ecHexInvalidLength);
  Result := AInputLen div 2;
  while AInputLen > 0 do
  begin
    AOutput^ := Digit shl 4;
    AOutput^ := AOutput^ or Digit;
    Inc(AOutput);
    Dec(AInputLen, 2);
  end;
end;

class function TRALHexadecimal.Encode(AValue: TStream): StringRAL;
var
  vStream : TStream;
begin
  vStream := EncodeAsStream(AValue);
  try
    Result := StreamToString(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.Encode(AValue: TBytes): StringRAL;
var
  vStream : TStream;
begin
  vStream := BytesToStream(AValue);
  try
    Result := Encode(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.Encode(const AValue: StringRAL; ABinary: boolean): StringRAL;
var
  vStream: TStream;
begin
  if AValue = '' then
    raise ERALException.Create(ecHMACEmptyText);

  if ABinary then
    vStream := StringToStream(AValue)
  else
    vStream := StringToStreamUTF8(AValue);

  try
    Result := Encode(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.EncodeAsBytes(AValue: TStream): TBytes;
var
  vStream: TStream;
begin
  vStream := EncodeAsStream(AValue);
  try
    Result := StreamToBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.EncodeAsBytes(const AValue: StringRAL): TBytes;
var
  vStream: TStream;
begin
  vStream := StringToStream(AValue);
  try
    Result := EncodeAsBytes(vStream);
  finally
    FreeAndNil(vStream);
  end;
end;

class function TRALHexadecimal.EncodeAsStream(AValue: TStream): TStream;
var
  vInBuf: array of Byte;
  vOutBuf: array of Byte;
  vBytesRead, vBytesWrite: IntegerRAL;
  vPosition, vSize: Int64RAL;
begin
  AValue.Position := 0;
  vPosition := 0;
  vSize := AValue.Size;

  if vSize > DEFAULTBUFFERSTREAMSIZE then
    vBytesRead := DEFAULTBUFFERSTREAMSIZE
  else
    vBytesRead := AValue.Size;

  vBytesWrite := vBytesRead * 2;

  SetLength(vInBuf, vBytesRead);
  SetLength(vOutBuf, vBytesWrite);

  Result := TMemoryStream.Create;
  Result.Size := AValue.Size * 2;

  while vPosition < vSize do
  begin
    vBytesRead := AValue.Read(vInBuf[0], Length(vInBuf));
    vBytesWrite := EncodeHex(@vInBuf[0], @vOutBuf[0], vBytesRead);

    Result.Write(vOutbuf[0], vBytesWrite);

    vPosition := vPosition + vBytesRead;
  end;
  Result.Position := 0;
end;

class function TRALHexadecimal.EncodeHex(AInput, AOutput: PByte;
  AInputLen: integer): integer;
const
  HexByte: array[0..15] of Byte = (48, 49, 50, 51, 52, 53, 54, 55, 56, 57, 97,
                                   98, 99, 100, 101, 102);
begin
  Result := AInputLen * 2;
  while AInputLen > 0 do
  begin
    AOutput^ := HexByte[(AInput^ shr 4) and $0f];
    Inc(AOutput, 1);
    AOutput^ := HexByte[AInput^ and $0f];
    Inc(AOutput, 1);

    Inc(AInput, 1);
    AInputLen := AInputLen - 1;
  end;
end;

end.
