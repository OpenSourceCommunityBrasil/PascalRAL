/// BSON (bsonspec.org) read and written through TRALJSON values.
unit RALBSON;

{$IFDEF FPC}
{$mode delphi}
{$H+}
{$ENDIF}

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes,
  SysUtils,
  RALJson, RALTypes;

const
  /// The key that wraps a root that is not a document.
  RALBSONRootElementKey = '$RALElement';
  { Deepest nesting of documents (the root is 1, also a root array: the
    RALBSONRootElementKey document that wraps it does not count) Parse, Encode
    and SaveToStream accept when given no MaxDepth; a MaxDepth of 0 sets no
    limit. }
  RALBSONDefaultMaxDepth = RALJSONDefaultMaxDepth;

type
  /// BSON roots are documents. Canonical mode preserves BSON numeric types.
  TRALBSON = class
  public
    { The BSON of Document; InterpretExtendedJSON turns $-keys into their BSON types. 0
      limits mean none, and MaxDepth starts at RALBSONDefaultMaxDepth. }
    class function Encode(
      Document: TRALJSON;
      InterpretExtendedJSON: Boolean = True;
      MaxDocumentSize: Integer = 0;
      MaxDepth: Integer = RALBSONDefaultMaxDepth
    ): TBytes; static;
    { Reads BSON bytes; Canonical keeps the BSON types as extended JSON. 0 limits mean
      none, and MaxDepth starts at RALBSONDefaultMaxDepth; the caller frees the
      result. }
    class function Parse(
      const Bytes: TBytes;
      Canonical: Boolean = True;
      MaxDocumentSize: Integer = 0;
      MaxDepth: Integer = RALBSONDefaultMaxDepth;
      UnwrapRootElement: Boolean = True
    ): TRALJSON; overload; static;
    { Reads BSON from a stream; Canonical keeps the BSON types as extended JSON. 0
      limits mean none, and MaxDepth starts at RALBSONDefaultMaxDepth; the caller
      frees the result. }
    class function Parse(
      Stream: TStream;
      Canonical: Boolean = True;
      MaxDocumentSize: Integer = 0;
      MaxDepth: Integer = RALBSONDefaultMaxDepth;
      UnwrapRootElement: Boolean = True
    ): TRALJSON; overload; static;
    { Writes the BSON of Document to Stream. 0 limits mean none, and MaxDepth
      starts at RALBSONDefaultMaxDepth. }
    class procedure SaveToStream(
      Document: TRALJSON;
      Stream: TStream;
      InterpretExtendedJSON: Boolean = True;
      MaxDocumentSize: Integer = 0;
      MaxDepth: Integer = RALBSONDefaultMaxDepth
    ); static;
  end;

  { Writes BSON into a stream as it goes, element by element, for data too
    large to hold as a TRALJSON tree first (the BSON storage writes a dataset
    a record at a time): all it keeps is one entry per level open.
    BeginDocument opens a root document (its name is not written), then
    documents and arrays inside it; the Write methods add an element to the
    level open; EndDocument closes that level and fills in its length. Inside
    an array an element is named by its index and AName is not written. The
    bytes are those TRALBSON.Encode writes for the same values, except that a
    double goes as its exact bits (any NaN as the one NaN of the text form).
    The lengths are filled in by seeking back: into a stream that cannot seek
    (a pipe, a compressor) the document goes through a buffer when its root
    closes. After an error the stream holds what was written up to it. }
  TRALBSONStreamWriter = class
  private type
    /// A document or an array being written.
    TLevel = record
      /// Elements written into it.
      Count: Integer;
      /// Whether it is an array, whose elements are named by their index.
      IsArray: Boolean;
      /// Position of its length.
      Start: Int64;
    end;
  private
    /// Levels open; the innermost is FLevels[FDepth - 1].
    FDepth: Integer;
    FLevels: array of TLevel;
    /// Where a buffered document goes when its root closes; nil when written in place.
    FTarget: TStream;
    /// The TRALBSONWriter of the bytes, into the stream or into its own buffer.
    FWriter: TObject;

    /// Opens a level after its head was written.
    procedure Open(AIsArray: Boolean);
    /// Writes the type and the name of a new element of the level open.
    procedure WriteHead(AKind: Byte; const AName: StringRAL);
  public
    { A writer into AStream from its position. AMaxDocumentSize bounds the
      bytes of each root document (0 = none); AMaxDepth the nesting, the root
      being 1. }
    constructor Create(AStream: TStream; AMaxDocumentSize: Integer = 0;
      AMaxDepth: Integer = RALBSONDefaultMaxDepth);
    destructor Destroy; override;

    /// Opens an array as an element of the level open.
    procedure BeginArray(const AName: StringRAL);
    /// Opens the root document, or a document as an element of the level open.
    procedure BeginDocument(const AName: StringRAL = '');
    /// Closes the innermost level; closing the root ends the document.
    procedure EndDocument;
    /// Writes a boolean.
    procedure WriteBoolean(const AName: StringRAL; AValue: Boolean);
    /// Writes a double (BSON type 1).
    procedure WriteDouble(const AName: StringRAL; AValue: Double);
    /// Writes a 32-bit integer (BSON type 16).
    procedure WriteInt32(const AName: StringRAL; AValue: Integer);
    /// Writes a 64-bit integer (BSON type 18).
    procedure WriteInt64(const AName: StringRAL; AValue: Int64);
    /// Writes a null.
    procedure WriteNull(const AName: StringRAL);
    /// Writes a string, which must be valid UTF-8.
    procedure WriteString(const AName, AValue: StringRAL);
    { Writes a date (BSON type 9): AValue is taken as it is, milliseconds since
      the Unix epoch by the specification. }
    procedure WriteUTCDateTime(const AName: StringRAL; AValue: Int64);
    { Writes a TRALJSON value as one element, its extended JSON ($numberLong,
      $binary...) turned into the BSON types, as TRALBSON.Encode does. }
    procedure WriteValue(const AName: StringRAL; AValue: TRALJSON);

    /// Levels open: 0 before the root and after it closes.
    property Depth: Integer read FDepth;
  end;

implementation

uses
  RALBase64, RALExceptions, RALErrorCodes;

type
  /// Reads BSON from a stream into TRALJSON values.
  TRALBSONReader = class
  private
    { Bytes the stream still had when reading began, High(Int64) when it cannot
      tell: no length read from the data may reach past them. }
    FAvailable: Int64;
    /// Whether BSON types are kept as extended JSON.
    FCanonical: Boolean;
    /// Deepest nesting read, 0 for no limit.
    FMaxDepth: Integer;
    /// Largest document read, 0 for no limit.
    FMaxDocumentSize: Integer;
    /// Bytes read so far.
    FPosition: Int64;
    /// The stream read.
    FStream: TStream;

    /// Reads an unsigned 32-bit little-endian value within Limit.
    function Read32(Limit: Int64): Cardinal;
    /// Reads an unsigned 64-bit little-endian value within Limit.
    function Read64(Limit: Int64): UInt64;
    /// Reads a byte within Limit.
    function ReadByte(Limit: Int64): Byte;
    /// Reads Count bytes within Limit; raises when the stream or the document ends first.
    procedure ReadRaw(
      var Buffer;
      Count: Integer;
      Limit: Int64
    );
    /// Reads a signed 32-bit value within Limit.
    function ReadSigned32(Limit: Int64): Integer;
    /// Reads a signed 64-bit value within Limit.
    function ReadSigned64(Limit: Int64): Int64;
    /// Reads a string, length-prefixed or null-terminated (CString), checked as UTF-8.
    function ReadText(
      Limit: Int64;
      CString: Boolean
    ): StringRAL;
    /// Reads the value of an element of a type.
    function ReadValue(
      Kind: Byte;
      Limit: Int64;
      Depth: Integer
    ): TRALJSON;
  public
    /// Creates a reader of AStream with its limits.
    constructor Create(
      Stream: TStream;
      Canonical: Boolean;
      MaxSize: Integer;
      MaxDepth: Integer
    );

    /// Reads a document or an array.
    function ReadDocument(
      IsArray: Boolean;
      Limit: Int64;
      Depth: Integer
    ): TRALJSON;
    /// Reads the root document, within what the stream holds.
    function ReadRoot: TRALJSON;
  end;

  /// Writes TRALJSON values as BSON.
  TRALBSONWriter = class
  private
    /// Position of FStream where the writing began.
    FBase: Int64;
    /// Whether $-keys are turned into their BSON types.
    FExtended: Boolean;
    /// Deepest nesting written, 0 for no limit.
    FMaxDepth: Integer;
    /// Largest document written, 0 for no limit.
    FMaxDocumentSize: Integer;
    /// Whether FStream is the writer's own buffer, freed with it.
    FOwnsStream: Boolean;
    FStream: TStream;

    /// Writes an unsigned 32-bit little-endian value.
    procedure Write32(Value: Cardinal);
    /// Writes an unsigned 64-bit little-endian value.
    procedure Write64(Value: UInt64);
    /// Writes a byte.
    procedure WriteByte(Value: Byte);
    /// Writes one element: type, name and value.
    procedure WriteElement(
      const Name: StringRAL;
      Value: TRALJSON;
      Depth: Integer
    );
    /// Writes Count bytes.
    procedure WriteRaw(
      const Buffer;
      Count: Integer
    );
    /// Writes a signed 32-bit value.
    procedure WriteSigned32(Value: Integer);
    /// Writes a signed 64-bit value.
    procedure WriteSigned64(Value: Int64);
    /// Writes a string, length-prefixed or null-terminated.
    procedure WriteText(
      const Value: StringRAL;
      CString: Boolean
    );
  public
    { Creates a writer with its limits, into Target from its position (which
      must seek back, for the lengths), or into a buffer of its own when nil. }
    constructor Create(
      Extended: Boolean;
      MaxSize: Integer;
      MaxDepth: Integer;
      Target: TStream = nil
    );
    destructor Destroy; override;

    /// Writes a document or an array.
    procedure WriteDocument(
      Value: TRALJSON;
      Depth: Integer
    );
    /// Writes the root, wrapped under RALBSONRootElementKey when it is not a document.
    procedure WriteRoot(Document: TRALJSON);

    /// The BSON written: the target, or the writer's own TMemoryStream.
    property Stream: TStream read FStream;
  end;

/// Raises for a negative size or depth limit.
procedure CheckLimits(
  MaxSize: Integer;
  MaxDepth: Integer
);
begin
  if (MaxSize < 0) or (MaxDepth < 0) then
    raise ERALException.Create(ecBSONNegativeLimits);
end;

/// Adds Value to Obj, freeing Value when the add raises.
procedure AddOwned(
  Obj: TRALJSONObject;
  const Name: StringRAL;
  Value: TRALJSON
);
begin
  try
    Obj.Add(Name, Value);
  except
    Value.Free;
    raise;
  end;
end;

/// A new object holding Value under Name; Value is freed when that fails.
function Wrap(
  const Name: StringRAL;
  Value: TRALJSON
): TRALJSONObject;
begin
  try
    Result := TRALJSONObject.Create;
  except
    Value.Free;
    raise;
  end;
  try
    AddOwned(Result, Name, Value);
  except
    Result.Free;
    raise;
  end;
end;

/// A new object holding the string Value under Name.
function WrapString(
  const Name: StringRAL;
  const Value: StringRAL
): TRALJSONObject;
begin
  Result := Wrap(Name, TRALJSONString.Create(Value));
end;

/// Value as a string; raises for anything else.
function RequireString(Value: TRALJSON): StringRAL;
begin
  if (Value = nil) or (Value.Kind <> rjkString) then
    raise ERALException.Create(ecExtendedJSONStringRequired);
  Result := Value.AsString;
end;

/// Value as an object; raises for anything else.
function RequireObject(
  Value: TRALJSON;
  Count: Integer
): TRALJSONObject;
begin
  if (Value = nil) or (Value.Kind <> rjkObject) then
    raise ERALException.Create(ecExtendedJSONObjectRequired);
  Result := Value.AsObject;
  if Result.Count <> Count then
    raise ERALException.Create(ecExtendedJSONInvalidMemberCount);
end;

/// The integer of a decimal text; raises when it is not one.
function IntegerText(const Text: StringRAL): Int64;
var
  Number: TRALJSONNumber;
begin
  Number := TRALJSONNumber.Create(Text);
  try
    Result := Number.AsInt64;
  finally
    Number.Free;
  end;
end;

/// The value of a hex digit; raises for anything else.
function HexValue(C: AnsiChar): Integer;
begin
  case C of
    '0'..'9':
      Result := Ord(C) - Ord('0');
    'a'..'f':
      Result := Ord(C) - Ord('a') + 10;
    'A'..'F':
      Result := Ord(C) - Ord('A') + 10;
  else
    raise ERALException.Create(ecHexInvalidText);
  end;
end;

/// Bytes as lowercase hex.
function ToHex(const Bytes: TBytes): StringRAL;
const
  Digits: StringRAL = '0123456789abcdef';
var
  I: Integer;
begin
  Result := '';
  if Length(Bytes) > MaxInt div 2 then
    raise EIntOverflow.Create('Hexadecimal output is too large.');
  SetLength(Result, Length(Bytes) * 2);
  for I := 0 to Length(Bytes) - 1 do
  begin
    Result[I * 2 + 1] := Digits[(Bytes[I] shr 4) + 1];
    Result[I * 2 + 2] := Digits[(Bytes[I] and 15) + 1];
  end;
end;

/// The bytes of a hex text of an exact length; raises otherwise.
function FromHex(
  const Text: StringRAL;
  Size: Integer
): TBytes;
var
  I: Integer;
begin
  Result := nil;
  if Length(Text) <> Size * 2 then
    raise ERALException.Create(ecHexInvalidLength);
  SetLength(Result, Size);
  for I := 0 to Size - 1 do
    Result[I] := HexValue(Text[I * 2 + 1]) * 16 + HexValue(Text[I * 2 + 2]);
end;

/// The text of a double given by its bits, NaN and Infinity included.
function FloatText(Bits: UInt64): StringRAL;
var
  Value: Double;
  Settings: TFormatSettings;
begin
  if (Bits and UInt64($7FF0000000000000)) = UInt64($7FF0000000000000) then
  begin
    if (Bits and UInt64($000FFFFFFFFFFFFF)) <> 0 then
      Exit('NaN');
    if (Bits shr 63) <> 0 then
      Exit('-Infinity');
    Exit('Infinity');
  end;
  if Bits = UInt64($8000000000000000) then
    Exit('-0.0');
  Move(Bits, Value, 8);
  {$IFDEF FPC}
  Settings := DefaultFormatSettings;
  {$ELSE}
  Settings := TFormatSettings.Create;
  {$ENDIF}
  Settings.DecimalSeparator := '.';
  Result := StringRAL(FloatToStrF(Value, ffGeneral, 17, 0, Settings));
  if (Pos(StringRAL('.'), Result) = 0) and (Pos(StringRAL('E'), Result) = 0) and (Pos(StringRAL('e'), Result) = 0) then
    Result := Result + '.0';
end;

/// The bits of a double given as text, NaN and Infinity included.
function FloatBits(const Text: StringRAL): UInt64;
var
  Value: Double;
  Number: TRALJSONNumber;
begin
  if Text = 'NaN' then
    Exit(UInt64($7FF8000000000000));
  if Text = 'Infinity' then
    Exit(UInt64($7FF0000000000000));
  if Text = '-Infinity' then
    Exit(UInt64($FFF0000000000000));
  Number := TRALJSONNumber.Create(Text);
  try
    Value := Number.AsNumber;
    Move(Value, Result, 8);
    if (Value = 0) and (Length(Text) > 0) and (Text[1] = '-') then
      Result := UInt64($8000000000000000);
  finally
    Number.Free;
  end;
end;

/// Raises unless the options are among ilmsux, in alphabetical order.
procedure ValidateRegexOptions(const Text: StringRAL);
var
  I: Integer;
begin
  for I := 1 to Length(Text) do
  begin
    if Pos(Text[I], StringRAL('ilmsux')) = 0 then
      raise ERALException.Create(ecBSONInvalidRegexOption);
    if (I > 1) and (Text[I] <= Text[I - 1]) then
      raise ERALException.Create(ecBSONRegexOptionsOrder);
  end;
end;

constructor TRALBSONReader.Create(
  Stream: TStream;
  Canonical: Boolean;
  MaxSize: Integer;
  MaxDepth: Integer
);
begin
  inherited Create;
  if Stream = nil then
    raise ERALException.Create(ecBSONSourceRequired);
  CheckLimits(MaxSize, MaxDepth);
  FStream := Stream;
  FCanonical := Canonical;
  FMaxDocumentSize := MaxSize;
  FMaxDepth := MaxDepth;
  try
    FAvailable := Stream.Size - Stream.Position;
  except
    // a stream that cannot tell its size: only the declared sizes bound it
    FAvailable := High(Int64);
  end;
end;

function TRALBSONReader.ReadRoot: TRALJSON;
begin
  { the declared sizes are the sender's: bounded by the bytes that really came,
    a header asking for 2 GB is refused before anything is allocated }
  Result := ReadDocument(False, FAvailable, 1);
end;

procedure TRALBSONReader.ReadRaw(
  var Buffer;
  Count: Integer;
  Limit: Int64
);
var
  Cursor: PByte;
  Remaining: Integer;
  ReadCount: Integer;
begin
  if (Count < 0) or (Count > Limit - FPosition) then
    raise ERALException.Create(ecBSONValueBeyondDocument);
  Cursor := @Buffer;
  Remaining := Count;
  while Remaining > 0 do
  begin
    ReadCount := FStream.Read(Cursor^, Remaining);
    if (ReadCount <= 0) or (ReadCount > Remaining) then
      raise ERALException.Create(ecBSONInvalidRead);
    Inc(Cursor, ReadCount);
    Inc(FPosition, ReadCount);
    Dec(Remaining, ReadCount);
  end;
end;

function TRALBSONReader.ReadByte(Limit: Int64): Byte;
begin
  ReadRaw(Result, 1, Limit);
end;

function TRALBSONReader.Read32(Limit: Int64): Cardinal;
var
  Bytes: array[0..3] of Byte;
begin
  ReadRaw(Bytes, 4, Limit);
  Result := Cardinal(Bytes[0]) or (Cardinal(Bytes[1]) shl 8) or
    (Cardinal(Bytes[2]) shl 16) or (Cardinal(Bytes[3]) shl 24);
end;

function TRALBSONReader.Read64(Limit: Int64): UInt64;
var
  LowPart: Cardinal;
  HighPart: Cardinal;
begin
  LowPart := Read32(Limit);
  HighPart := Read32(Limit);
  Result := UInt64(LowPart) or (UInt64(HighPart) shl 32);
end;

function TRALBSONReader.ReadSigned32(Limit: Int64): Integer;
var
  Bits: Cardinal;
begin
  Bits := Read32(Limit);
  Move(Bits, Result, 4);
end;

function TRALBSONReader.ReadSigned64(Limit: Int64): Int64;
var
  Bits: UInt64;
begin
  Bits := Read64(Limit);
  Move(Bits, Result, 8);
end;

function TRALBSONReader.ReadText(
  Limit: Int64;
  CString: Boolean
): StringRAL;
var
  Bytes: RawByteString;
  Count: Integer;
  Capacity: Integer;
  Value: Byte;
begin
  if not CString then
  begin
    Count := ReadSigned32(Limit);
    if (Count < 1) or (Count > Limit - FPosition) then
      raise ERALException.Create(ecBSONInvalidStringLength);
    SetLength(Bytes, Count - 1);
    if Count > 1 then
      ReadRaw(Bytes[1], Count - 1, Limit);
    if ReadByte(Limit) <> 0 then
      raise ERALException.Create(ecBSONMissingStringTerminator);
  end
  else
  begin
    Count := 0;
    Capacity := 0;
    repeat
      Value := ReadByte(Limit);
      if Value = 0 then
        Break;
      if Count = Capacity then
      begin
        if Capacity > MaxInt div 2 then
          raise EIntOverflow.Create('BSON key is too large.');
        Capacity := Capacity * 2;
        if Capacity < 64 then
          Capacity := 64;
        SetLength(Bytes, Capacity);
      end;
      Inc(Count);
      Bytes[Count] := AnsiChar(Value);
    until False;
    SetLength(Bytes, Count);
  end;
  Result := TRALJSON.DecodeUTF8(Bytes);
end;

function TRALBSONReader.ReadDocument(
  IsArray: Boolean;
  Limit: Int64;
  Depth: Integer
): TRALJSON;
var
  Start: Int64;
  Finish: Int64;
  Size: Integer;
  Kind: Byte;
  Name: StringRAL;
  Value: TRALJSON;
  Index: Integer;
begin
  if (FMaxDepth > 0) and (Depth > FMaxDepth) then
    raise ERALException.Create(ecBSONDepthExceeded);
  Start := FPosition;
  Size := ReadSigned32(Limit);
  if (Size < 5) or (Size - 4 > Limit - FPosition) then
    raise ERALException.Create(ecBSONInvalidDocumentLength);
  if (FMaxDocumentSize > 0) and (Size > FMaxDocumentSize) then
    raise ERALException.Create(ecBSONDocumentTooLarge);
  Finish := Start + Size;
  if IsArray then
    Result := TRALJSONArray.Create
  else
    Result := TRALJSONObject.Create;
  try
    Index := 0;
    while FPosition < Finish - 1 do
    begin
      Kind := ReadByte(Finish - 1);
      if Kind = 0 then
        raise ERALException.Create(ecBSONPrematureDocumentTerminator);
      Name := ReadText(Finish - 1, True);
      if IsArray then
      begin
        if string(Name) <> IntToStr(Index) then
          raise ERALException.Create(ecBSONNonSequentialArrayIndexes);
      end
      else if Result.AsObject.Find(Name) <> nil then
        raise ERALException.CreateFmt(ecBSONDuplicateMember, [Name]);
      { the document that wraps a root that is not one is not a level of the
        caller's tree: what it holds counts as the root, as WriteRoot wrote it }
      if (Depth = 1) and (Name = RALBSONRootElementKey) then
        Value := ReadValue(Kind, Finish - 1, 0)
      else
        Value := ReadValue(Kind, Finish - 1, Depth);
      try
        if IsArray then
          Result.AsArray.Add(Value)
        else
          Result.AsObject.Add(Name, Value);
      except
        Value.Free;
        raise;
      end;
      Inc(Index);
    end;
    if ReadByte(Finish) <> 0 then
      raise ERALException.Create(ecBSONMissingDocumentTerminator);
  except
    Result.Free;
    raise;
  end;
end;

function TRALBSONReader.ReadValue(
  Kind: Byte;
  Limit: Int64;
  Depth: Integer
): TRALJSON;
var
  Text: StringRAL;
  Name: StringRAL;
  Number: Int64;
  Bits: UInt64;
  Size: Integer;
  SubType: Byte;
  Bytes: TBytes;
  Obj: TRALJSONObject;
  Scope: TRALJSON;
  Finish: Int64;
  Stamp: Cardinal;
  Increment: Cardinal;
begin
  case Kind of
    $01:
      begin
        Bits := Read64(Limit);
        Text := FloatText(Bits);
        if FCanonical or ((Bits and UInt64($7FF0000000000000)) = UInt64($7FF0000000000000)) then
          Result := WrapString('$numberDouble', Text)
        else
          Result := TRALJSONNumber.Create(Text);
      end;
    $02:
      Result := TRALJSONString.Create(ReadText(Limit, False));
    $03:
      Result := ReadDocument(False, Limit, Depth + 1);
    $04:
      Result := ReadDocument(True, Limit, Depth + 1);
    $05:
      begin
        Size := ReadSigned32(Limit);
        SubType := ReadByte(Limit);
        if (Size < 0) or (Size > Limit - FPosition) then
          raise ERALException.Create(ecBSONInvalidBinaryLength);
        if SubType = 2 then
        begin
          if Size < 4 then
            raise ERALException.Create(ecBSONInvalidOldBinaryLength);
          if ReadSigned32(Limit) <> Size - 4 then
            raise ERALException.Create(ecBSONOldBinaryLengthMismatch);
          Dec(Size, 4);
        end;
        SetLength(Bytes, Size);
        if Size > 0 then
          ReadRaw(Bytes[0], Size, Limit);
        Obj := TRALJSONObject.Create;
        try
          AddOwned(Obj, 'base64', TRALJSONString.Create(TRALBase64.Encode(Bytes)));
          AddOwned(Obj, 'subType', TRALJSONString.Create(StringRAL(LowerCase(IntToHex(SubType, 2)))));
        except
          Obj.Free;
          raise;
        end;
        Result := Wrap('$binary', Obj);
      end;
    $06:
      Result := Wrap('$undefined', TRALJSONBoolean.Create(True));
    $07:
      begin
        SetLength(Bytes, 12);
        ReadRaw(Bytes[0], 12, Limit);
        Result := WrapString('$oid', ToHex(Bytes));
      end;
    $08:
      begin
        SubType := ReadByte(Limit);
        if SubType > 1 then
          raise ERALException.Create(ecBSONInvalidBoolean);
        Result := TRALJSONBoolean.Create(SubType = 1);
      end;
    $09:
      Result := Wrap('$date', WrapString('$numberLong', StringRAL(IntToStr(ReadSigned64(Limit)))));
    $0A:
      Result := TRALJSONNull.Create;
    $0B:
      begin
        Text := ReadText(Limit, True);
        Name := ReadText(Limit, True);
        ValidateRegexOptions(Name);
        Obj := TRALJSONObject.Create;
        try
          AddOwned(Obj, 'pattern', TRALJSONString.Create(Text));
          AddOwned(Obj, 'options', TRALJSONString.Create(Name));
        except
          Obj.Free;
          raise;
        end;
        Result := Wrap('$regularExpression', Obj);
      end;
    $0C:
      begin
        Text := ReadText(Limit, False);
        SetLength(Bytes, 12);
        ReadRaw(Bytes[0], 12, Limit);
        Obj := TRALJSONObject.Create;
        try
          AddOwned(Obj, '$ref', TRALJSONString.Create(Text));
          AddOwned(Obj, '$id', WrapString('$oid', ToHex(Bytes)));
        except
          Obj.Free;
          raise;
        end;
        Result := Wrap('$dbPointer', Obj);
      end;
    $0D:
      Result := WrapString('$code', ReadText(Limit, False));
    $0E:
      Result := WrapString('$symbol', ReadText(Limit, False));
    $0F:
      begin
        Finish := FPosition;
        Size := ReadSigned32(Limit);
        if (Size < 14) or (Size - 4 > Limit - FPosition) then
          raise ERALException.Create(ecBSONInvalidCodeWithScopeLength);
        Inc(Finish, Size);
        Text := ReadText(Finish, False);
        Scope := ReadDocument(False, Finish, Depth + 1);
        try
          if FPosition <> Finish then
            raise ERALException.Create(ecBSONCodeWithScopeLengthMismatch);
          Obj := WrapString('$code', Text);
        except
          Scope.Free;
          raise;
        end;
        try
          AddOwned(Obj, '$scope', Scope);
        except
          Obj.Free;
          raise;
        end;
        Result := Obj;
      end;
    $10, $12:
      begin
        if Kind = $10 then
          Number := ReadSigned32(Limit)
        else
          Number := ReadSigned64(Limit);
        Text := StringRAL(IntToStr(Number));
        if FCanonical then
        begin
          if Kind = $10 then
            Name := '$numberInt'
          else
            Name := '$numberLong';
          Result := WrapString(Name, Text);
        end
        else
          Result := TRALJSONNumber.Create(Text);
      end;
    $11:
      begin
        Increment := Read32(Limit);
        Stamp := Read32(Limit);
        Obj := TRALJSONObject.Create;
        try
          AddOwned(Obj, 't', TRALJSONNumber.Create(StringRAL(IntToStr(Int64(Stamp)))));
          AddOwned(Obj, 'i', TRALJSONNumber.Create(StringRAL(IntToStr(Int64(Increment)))));
        except
          Obj.Free;
          raise;
        end;
        Result := Wrap('$timestamp', Obj);
      end;
    $13:
      raise ERALException.Create(ecBSONDecimal128Unsupported);
    $7F:
      Result := Wrap('$maxKey', TRALJSONNumber.Create('1'));
    $FF:
      Result := Wrap('$minKey', TRALJSONNumber.Create('1'));
  else
    raise ERALException.CreateFmt(ecBSONUnknownType, [Kind]);
  end;
end;

constructor TRALBSONWriter.Create(
  Extended: Boolean;
  MaxSize: Integer;
  MaxDepth: Integer;
  Target: TStream
);
begin
  inherited Create;
  CheckLimits(MaxSize, MaxDepth);
  FExtended := Extended;
  FMaxDocumentSize := MaxSize;
  FMaxDepth := MaxDepth;
  FOwnsStream := Target = nil;
  if FOwnsStream then
    FStream := TMemoryStream.Create
  else
    FStream := Target;
  FBase := FStream.Position;
end;

destructor TRALBSONWriter.Destroy;
begin
  if FOwnsStream then
    FStream.Free;
  inherited;
end;

procedure TRALBSONWriter.WriteRaw(
  const Buffer;
  Count: Integer
);
var
  Written: Int64;
begin
  Written := FStream.Position - FBase;
  if (Count < 0) or (Count > MaxInt - Written) then
    raise EIntOverflow.Create('BSON output exceeds Int32 capacity.');
  if (FMaxDocumentSize > 0) and (Count > FMaxDocumentSize - Written) then
    raise ERALException.Create(ecBSONOutputTooLarge);
  if Count > 0 then
    FStream.WriteBuffer(Buffer, Count);
end;

procedure TRALBSONWriter.WriteByte(Value: Byte);
begin
  WriteRaw(Value, 1);
end;

procedure TRALBSONWriter.Write32(Value: Cardinal);
var
  Bytes: array[0..3] of Byte;
  I: Integer;
begin
  for I := 0 to 3 do
    Bytes[I] := Byte((Value shr (I * 8)) and 255);
  WriteRaw(Bytes, 4);
end;

procedure TRALBSONWriter.Write64(Value: UInt64);
begin
  Write32(Cardinal(Value and UInt64($FFFFFFFF)));
  Write32(Cardinal(Value shr 32));
end;

procedure TRALBSONWriter.WriteSigned32(Value: Integer);
var
  Bits: Cardinal;
begin
  Move(Value, Bits, 4);
  Write32(Bits);
end;

procedure TRALBSONWriter.WriteSigned64(Value: Int64);
var
  Bits: UInt64;
begin
  Move(Value, Bits, 8);
  Write64(Bits);
end;

procedure TRALBSONWriter.WriteText(
  const Value: StringRAL;
  CString: Boolean
);
var
  Bytes: RawByteString;
begin
  Bytes := TRALJSON.EncodeUTF8(Value);
  if CString then
  begin
    if Pos(AnsiString(#0), Bytes) <> 0 then
      raise ERALException.Create(ecBSONCStringContainsNUL);
  end
  else
  begin
    if Length(Bytes) = MaxInt then
      raise EIntOverflow.Create('BSON string is too large.');
    WriteSigned32(Length(Bytes) + 1);
  end;
  if Length(Bytes) > 0 then
    WriteRaw(Bytes[1], Length(Bytes));
  WriteByte(0);
end;

procedure TRALBSONWriter.WriteDocument(
  Value: TRALJSON;
  Depth: Integer
);
var
  Start: Int64;
  Finish: Int64;
  I: Integer;
begin
  if (FMaxDepth > 0) and (Depth > FMaxDepth) then
    raise ERALException.Create(ecBSONDepthExceeded);
  if (Value = nil) or not (Value.Kind in [rjkObject, rjkArray]) then
    raise ERALException.Create(ecBSONDocumentRequired);
  Start := FStream.Position;
  Write32(0);
  if Value.Kind = rjkObject then
    for I := 0 to Value.AsObject.Count - 1 do
      WriteElement(Value.AsObject.Names[I], Value.AsObject.Items[I], Depth)
  else
    for I := 0 to Value.AsArray.Count - 1 do
      WriteElement(StringRAL(IntToStr(I)), Value.AsArray[I], Depth);
  WriteByte(0);
  Finish := FStream.Position;
  if Finish - Start > MaxInt then
    raise EIntOverflow.Create('BSON document exceeds Int32 capacity.');
  FStream.Position := Start;
  WriteSigned32(Finish - Start);
  FStream.Position := Finish;
end;

/// The BSON type an extended JSON object stands for, or -1 when it is a plain object.
function ExtendedType(Obj: TRALJSONObject): Integer;
var
  Name: StringRAL;
begin
  Result := -1;
  if (Obj.Count = 2) and (Obj.Find('$code') <> nil) and (Obj.Find('$scope') <> nil) then
    Exit($0F);
  if Obj.Count <> 1 then
    Exit;
  Name := Obj.Names[0];
  if Name = '$numberDouble' then
    Result := $01
  else if Name = '$binary' then
    Result := $05
  else if Name = '$undefined' then
    Result := $06
  else if Name = '$oid' then
    Result := $07
  else if Name = '$date' then
    Result := $09
  else if Name = '$regularExpression' then
    Result := $0B
  else if Name = '$dbPointer' then
    Result := $0C
  else if Name = '$code' then
    Result := $0D
  else if Name = '$symbol' then
    Result := $0E
  else if Name = '$numberInt' then
    Result := $10
  else if Name = '$timestamp' then
    Result := $11
  else if Name = '$numberLong' then
    Result := $12
  else if Name = '$numberDecimal' then
    Result := $13
  else if Name = '$maxKey' then
    Result := $7F
  else if Name = '$minKey' then
    Result := $FF;
end;

/// Value as an unsigned 32-bit integer; raises otherwise.
function RequireUInt32(Value: TRALJSON): Cardinal;
var
  Number: Int64;
begin
  if (Value = nil) or (Value.Kind <> rjkNumber) then
    raise ERALException.Create(ecBSONTimestampUnsignedRequired);
  Number := Value.AsInt64;
  if (Number < 0) or (Number > Int64(High(Cardinal))) then
    raise ERALException.Create(ecBSONTimestampUInt32Range);
  Result := Number;
end;

procedure TRALBSONWriter.WriteElement(
  const Name: StringRAL;
  Value: TRALJSON;
  Depth: Integer
);
var
  Kind: Integer;
  Obj: TRALJSONObject;
  Payload: TRALJSONObject;
  Text: StringRAL;
  Number: Int64;
  Bytes: TBytes;
  Start: Int64;
  Finish: Int64;
  SubType: Byte;
begin
  if Value = nil then
    raise ERALException.Create(ecBSONValueRequired);
  Obj := nil;
  Kind := -1;
  if FExtended and (Value.Kind = rjkObject) then
  begin
    Obj := Value.AsObject;
    Kind := ExtendedType(Obj);
  end;
  if Kind < 0 then
    case Value.Kind of
      rjkObject:
        Kind := $03;
      rjkArray:
        Kind := $04;
      rjkString:
        Kind := $02;
      rjkBoolean:
        Kind := $08;
      rjkNull:
        Kind := $0A;
      rjkNumber:
        begin
          Text := Value.ToJSON;
          if (Pos(StringRAL('.'), Text) > 0) or (Pos(StringRAL('e'), Text) > 0) or (Pos(StringRAL('E'), Text) > 0) then
            Kind := $01
          else
          begin
            Number := Value.AsInt64;
            if (Number >= Low(Integer)) and (Number <= High(Integer)) then
              Kind := $10
            else
              Kind := $12;
          end;
        end;
    end;
  if Kind = $13 then
    raise ERALException.Create(ecBSONDecimal128Unsupported);
  WriteByte(Kind);
  WriteText(Name, True);
  case Kind of
    $01:
      begin
        if Obj <> nil then
          Text := RequireString(Obj['$numberDouble'])
        else
          Text := Value.ToJSON;
        Write64(FloatBits(Text));
      end;
    $02: WriteText(Value.AsString, False);
    $03, $04: WriteDocument(Value, Depth + 1);
    $05:
      begin
        Payload := RequireObject(Obj['$binary'], 2);
        Text := RequireString(Payload['subType']);
        if (Length(Text) < 1) or (Length(Text) > 2) then
          raise ERALException.Create(ecBSONInvalidBinarySubtype);
        SubType := HexValue(Text[1]);
        if Length(Text) = 2 then
          SubType := SubType * 16 + HexValue(Text[2]);
        Bytes := TRALBase64.DecodeAsBytes(RequireString(Payload['base64']));
        if SubType = 2 then
        begin
          if Length(Bytes) > MaxInt - 4 then
            raise EIntOverflow.Create('BSON binary is too large.');
          WriteSigned32(Length(Bytes) + 4);
        end
        else
          WriteSigned32(Length(Bytes));
        WriteByte(SubType);
        if SubType = 2 then
          WriteSigned32(Length(Bytes));
        if Length(Bytes) > 0 then
          WriteRaw(Bytes[0], Length(Bytes));
      end;
    $06:
      if (Obj['$undefined'].Kind <> rjkBoolean) or not Obj['$undefined'].AsBoolean then
        raise ERALException.Create(ecBSONInvalidUndefined);
    $07:
      begin
        Bytes := FromHex(RequireString(Obj['$oid']), 12);
        WriteRaw(Bytes[0], 12);
      end;
    $08: WriteByte(Ord(Value.AsBoolean));
    $09:
      begin
        Payload := RequireObject(Obj['$date'], 1);
        WriteSigned64(IntegerText(RequireString(Payload['$numberLong'])));
      end;
    $0A: ;
    $0B:
      begin
        Payload := RequireObject(Obj['$regularExpression'], 2);
        Text := RequireString(Payload['options']);
        ValidateRegexOptions(Text);
        WriteText(RequireString(Payload['pattern']), True);
        WriteText(Text, True);
      end;
    $0C:
      begin
        Payload := RequireObject(Obj['$dbPointer'], 2);
        WriteText(RequireString(Payload['$ref']), False);
        Payload := RequireObject(Payload['$id'], 1);
        Bytes := FromHex(RequireString(Payload['$oid']), 12);
        WriteRaw(Bytes[0], 12);
      end;
    $0D: WriteText(RequireString(Obj['$code']), False);
    $0E: WriteText(RequireString(Obj['$symbol']), False);
    $0F:
      begin
        Payload := RequireObject(Obj['$scope'], Obj['$scope'].AsObject.Count);
        Start := FStream.Position;
        Write32(0);
        WriteText(RequireString(Obj['$code']), False);
        WriteDocument(Payload, Depth + 1);
        Finish := FStream.Position;
        FStream.Position := Start;
        WriteSigned32(Finish - Start);
        FStream.Position := Finish;
      end;
    $10, $12:
      begin
        if Obj <> nil then
          Number := IntegerText(RequireString(Obj.Items[0]))
        else
          Number := Value.AsInt64;
        if Kind = $10 then
        begin
          if (Number < Low(Integer)) or (Number > High(Integer)) then
            raise ERALException.Create(ecBSONNumberIntRange);
          WriteSigned32(Number);
        end
        else
          WriteSigned64(Number);
      end;
    $11:
      begin
        Payload := RequireObject(Obj['$timestamp'], 2);
        Write32(RequireUInt32(Payload['i']));
        Write32(RequireUInt32(Payload['t']));
      end;
    $7F, $FF:
      begin
        if (Obj.Items[0].Kind <> rjkNumber) or (Obj.Items[0].AsInt64 <> 1) then
          raise ERALException.Create(ecBSONInvalidMinMaxKey);
      end;
  end;
end;

procedure TRALBSONWriter.WriteRoot(Document: TRALJSON);
var
  Finish: Int64;
begin
  if Document = nil then
    raise ERALException.Create(ecBSONRootRequired);
  if Document.Kind = rjkObject then
  begin
    WriteDocument(Document, 1);
    Exit;
  end;
  { the wrapper is not a level of the caller's tree: the root it holds is
    level 1, as an object root is }
  Write32(0);
  WriteElement(RALBSONRootElementKey, Document, 0);
  WriteByte(0);
  Finish := FStream.Position;
  FStream.Position := FBase;
  WriteSigned32(Finish - FBase);
  FStream.Position := Finish;
end;

{ TRALBSONStreamWriter }

/// Whether AStream can go back to where it is, as filling in a length needs.
function CanSeekBack(AStream: TStream): Boolean;
var
  Position: Int64;
begin
  // a stream that cannot seek raises (a compressor) or answers -1 (a pipe)
  try
    Position := AStream.Seek(0, soCurrent);
    Result := (Position >= 0) and (AStream.Seek(Position, soBeginning) = Position);
  except
    Result := False;
  end;
end;

constructor TRALBSONStreamWriter.Create(AStream: TStream; AMaxDocumentSize: Integer;
  AMaxDepth: Integer);
begin
  inherited Create;
  if AStream = nil then
    raise ERALException.Create(ecBSONDestinationRequired);
  if CanSeekBack(AStream) then
    FWriter := TRALBSONWriter.Create(True, AMaxDocumentSize, AMaxDepth, AStream)
  else
  begin
    FWriter := TRALBSONWriter.Create(True, AMaxDocumentSize, AMaxDepth);
    FTarget := AStream;
  end;
end;

destructor TRALBSONStreamWriter.Destroy;
begin
  FWriter.Free;
  inherited Destroy;
end;

procedure TRALBSONStreamWriter.Open(AIsArray: Boolean);
var
  Writer: TRALBSONWriter;
begin
  Writer := TRALBSONWriter(FWriter);
  // the root is level 1, as for TRALBSON.Encode
  if (Writer.FMaxDepth > 0) and (FDepth + 1 > Writer.FMaxDepth) then
    raise ERALException.Create(ecBSONDepthExceeded);
  if FDepth = Length(FLevels) then
    SetLength(FLevels, FDepth + 8);
  // AMaxDocumentSize is counted from the start of each root document
  if FDepth = 0 then
    Writer.FBase := Writer.FStream.Position;
  FLevels[FDepth].Count := 0;
  FLevels[FDepth].IsArray := AIsArray;
  FLevels[FDepth].Start := Writer.FStream.Position;
  Inc(FDepth);
  Writer.Write32(0);
end;

procedure TRALBSONStreamWriter.WriteHead(AKind: Byte; const AName: StringRAL);
var
  Writer: TRALBSONWriter;
  Digits: array[0..11] of AnsiChar;
  Index, First: Integer;
begin
  if FDepth = 0 then
    raise ERALException.Create(ecBSONRootRequired);
  Writer := TRALBSONWriter(FWriter);
  Writer.WriteByte(AKind);
  if FLevels[FDepth - 1].IsArray then
  begin
    // the index as decimal digits and the NUL, without a string per element
    Index := FLevels[FDepth - 1].Count;
    First := High(Digits);
    Digits[First] := #0;
    repeat
      Dec(First);
      Digits[First] := AnsiChar(Ord('0') + Index mod 10);
      Index := Index div 10;
    until Index = 0;
    Writer.WriteRaw(Digits[First], Length(Digits) - First);
  end
  else
    Writer.WriteText(AName, True);
  Inc(FLevels[FDepth - 1].Count);
end;

procedure TRALBSONStreamWriter.BeginArray(const AName: StringRAL);
begin
  // a root is a document, never an array
  if FDepth = 0 then
    raise ERALException.Create(ecBSONDocumentRequired);
  WriteHead($04, AName);
  Open(True);
end;

procedure TRALBSONStreamWriter.BeginDocument(const AName: StringRAL);
begin
  if FDepth > 0 then
    WriteHead($03, AName);
  Open(False);
end;

procedure TRALBSONStreamWriter.EndDocument;
var
  Writer: TRALBSONWriter;
  Start, Finish: Int64;
begin
  if FDepth = 0 then
    raise ERALException.Create(ecBSONDocumentRequired);
  Writer := TRALBSONWriter(FWriter);
  Writer.WriteByte(0);
  Start := FLevels[FDepth - 1].Start;
  Finish := Writer.FStream.Position;
  if Finish - Start > MaxInt then
    raise EIntOverflow.Create('BSON document exceeds Int32 capacity.');
  Writer.FStream.Position := Start;
  Writer.WriteSigned32(Finish - Start);
  Writer.FStream.Position := Finish;
  Dec(FDepth);
  // a whole document in the buffer goes out, and the buffer starts again
  if (FDepth = 0) and (FTarget <> nil) then
  begin
    Writer.FStream.Position := 0;
    FTarget.CopyFrom(Writer.FStream, Writer.FStream.Size);
    Writer.FStream.Size := 0;
  end;
end;

procedure TRALBSONStreamWriter.WriteBoolean(const AName: StringRAL; AValue: Boolean);
begin
  WriteHead($08, AName);
  TRALBSONWriter(FWriter).WriteByte(Ord(AValue));
end;

procedure TRALBSONStreamWriter.WriteDouble(const AName: StringRAL; AValue: Double);
var
  Bits: UInt64;
begin
  WriteHead($01, AName);
  Move(AValue, Bits, 8);
  // every NaN as the one FloatBits gives 'NaN': the bytes of the text form
  if ((Bits and UInt64($7FF0000000000000)) = UInt64($7FF0000000000000)) and
     ((Bits and UInt64($000FFFFFFFFFFFFF)) <> 0) then
    Bits := UInt64($7FF8000000000000);
  TRALBSONWriter(FWriter).Write64(Bits);
end;

procedure TRALBSONStreamWriter.WriteInt32(const AName: StringRAL; AValue: Integer);
begin
  WriteHead($10, AName);
  TRALBSONWriter(FWriter).WriteSigned32(AValue);
end;

procedure TRALBSONStreamWriter.WriteInt64(const AName: StringRAL; AValue: Int64);
begin
  WriteHead($12, AName);
  TRALBSONWriter(FWriter).WriteSigned64(AValue);
end;

procedure TRALBSONStreamWriter.WriteNull(const AName: StringRAL);
begin
  WriteHead($0A, AName);
end;

procedure TRALBSONStreamWriter.WriteString(const AName, AValue: StringRAL);
begin
  WriteHead($02, AName);
  TRALBSONWriter(FWriter).WriteText(AValue, False);
end;

procedure TRALBSONStreamWriter.WriteUTCDateTime(const AName: StringRAL; AValue: Int64);
begin
  WriteHead($09, AName);
  TRALBSONWriter(FWriter).WriteSigned64(AValue);
end;

procedure TRALBSONStreamWriter.WriteValue(const AName: StringRAL; AValue: TRALJSON);
var
  Name: StringRAL;
begin
  if FDepth = 0 then
    raise ERALException.Create(ecBSONRootRequired);
  // WriteElement writes the type and the name itself
  if FLevels[FDepth - 1].IsArray then
    Name := StringRAL(IntToStr(FLevels[FDepth - 1].Count))
  else
    Name := AName;
  TRALBSONWriter(FWriter).WriteElement(Name, AValue, FDepth);
  Inc(FLevels[FDepth - 1].Count);
end;

class function TRALBSON.Parse(
  const Bytes: TBytes;
  Canonical: Boolean;
  MaxDocumentSize: Integer;
  MaxDepth: Integer;
  UnwrapRootElement: Boolean
): TRALJSON;
var
  Stream: TBytesStream;
begin
  Stream := TBytesStream.Create(Bytes);
  try
    Result := Parse(Stream, Canonical, MaxDocumentSize, MaxDepth, UnwrapRootElement);
    if Stream.Position <> Stream.Size then
    begin
      Result.Free;
      raise ERALException.Create(ecBSONUnexpectedTrailingBytes);
    end;
  finally
    Stream.Free;
  end;
end;

class function TRALBSON.Parse(
  Stream: TStream;
  Canonical: Boolean;
  MaxDocumentSize: Integer;
  MaxDepth: Integer;
  UnwrapRootElement: Boolean
): TRALJSON;
var
  Reader: TRALBSONReader;
  Wrapper: TRALJSONObject;
begin
  Reader := TRALBSONReader.Create(Stream, Canonical, MaxDocumentSize, MaxDepth);
  try
    Result := Reader.ReadRoot;
    if UnwrapRootElement then
    begin
      Wrapper := Result.AsObject;
      if (Wrapper.Count = 1) and (Wrapper.Find(RALBSONRootElementKey) <> nil) then
      begin
        Result := Wrapper.Extract(RALBSONRootElementKey);
        Wrapper.Free;
      end;
    end;
  finally
    Reader.Free;
  end;
end;

class function TRALBSON.Encode(
  Document: TRALJSON;
  InterpretExtendedJSON: Boolean;
  MaxDocumentSize: Integer;
  MaxDepth: Integer
): TBytes;
var
  Writer: TRALBSONWriter;
begin
  Result := nil;
  Writer := TRALBSONWriter.Create(InterpretExtendedJSON, MaxDocumentSize, MaxDepth);
  try
    Writer.WriteRoot(Document);
    SetLength(Result, Writer.Stream.Size);
    if Length(Result) > 0 then
      Move(TMemoryStream(Writer.Stream).Memory^, Result[0], Length(Result));
  finally
    Writer.Free;
  end;
end;

class procedure TRALBSON.SaveToStream(
  Document: TRALJSON;
  Stream: TStream;
  InterpretExtendedJSON: Boolean;
  MaxDocumentSize: Integer;
  MaxDepth: Integer
);
var
  Writer: TRALBSONWriter;
begin
  if Stream = nil then
    raise ERALException.Create(ecBSONDestinationRequired);
  Writer := TRALBSONWriter.Create(InterpretExtendedJSON, MaxDocumentSize, MaxDepth);
  try
    Writer.WriteRoot(Document);
    Writer.Stream.Position := 0;
    Stream.CopyFrom(Writer.Stream, Writer.Stream.Size);
  finally
    Writer.Free;
  end;
end;

end.
