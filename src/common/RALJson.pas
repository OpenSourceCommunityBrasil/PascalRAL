/// JSON values, UTF-8 conversion and incremental parsing.
unit RALJson;

{$IFDEF FPC}
{$mode delphi}
{$H+}
{$ENDIF}

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes,
  SysUtils,
  Contnrs,
  Variants,
  RALConsts, RALTypes, RALExceptions, RALErrorCodes;

const
  { Deepest nesting of objects and arrays ParseJSON, LoadFromStream and
    TRALJSONParser accept when given no MaxDepth; a MaxDepth of 0 sets no limit. }
  RALJSONDefaultMaxDepth = 512;

type

  TRALJSON = class;
  TRALJSONObject = class;
  TRALJSONArray = class;
  TRALJSONString = class;
  TRALJSONNumber = class;
  TRALJSONBoolean = class;

  /// The kind of a JSON value.
  TRALJSONKind = (rjkObject, rjkArray, rjkString, rjkNumber, rjkBoolean, rjkNull);

  { Containers own their children. Free only the root returned by ParseJSON.
    StringRAL text is UTF-8 on all supported compilers. }
  TRALJSON = class abstract
  private
    /// AsBoolean of a value that may be nil, which reads as null.
    function ReadBoolean: Boolean;
    /// AsInt64 of a value that may be nil, which reads as null.
    function ReadInt64: Int64;
    /// AsNumber of a value that may be nil, which reads as null.
    function ReadNumber: Double;
    /// AsString of a value that may be nil, which reads as null.
    function ReadString: StringRAL;
  protected
    function GetAsArray: TRALJSONArray;
    /// The value as a boolean, for a value that is not nil.
    function GetAsBoolean: Boolean; virtual;
    /// The value as an integer, for a value that is not nil.
    function GetAsInt64: Int64; virtual;
    /// The value as a number, for a value that is not nil.
    function GetAsNumber: Double; virtual;
    function GetAsObject: TRALJSONObject;
    /// The value as text, for a value that is not nil.
    function GetAsString: StringRAL; virtual;
    function GetIsNull: Boolean;
    function GetKind: TRALJSONKind; virtual; abstract;
  public
    /// AsNumber, or -1 for null or a value that is not a number.
    function AsFloat: Double;
    /// AsInt64, or -1 for null or a value that is not an integer.
    function AsInteger: Int64;
    /// The value as a Variant: Null, or its text.
    function AsValue: Variant;
    /// UTF-8 bytes as StringRAL, checked.
    class function DecodeUTF8(const Bytes: RawByteString): StringRAL; static;
    /// StringRAL as UTF-8 bytes.
    class function EncodeUTF8(const Text: StringRAL): RawByteString; static;
    /// The kind under its older name.
    function JsonType: TRALJSONType;
    { Parses the rest of Stream; 0 limits mean none, and MaxDepth starts at
      RALJSONDefaultMaxDepth. The caller frees the result. }
    class function LoadFromStream(Stream: TStream;
      MaxDocumentSize: Int64 = 0;
      MaxTokenSize: Integer = 0;
      MaxDepth: Integer = RALJSONDefaultMaxDepth
    ): TRALJSON; static;
    { Parses a text; 0 limits mean none, and MaxDepth starts at
      RALJSONDefaultMaxDepth. The caller frees the result. }
    class function ParseJSON(const Text: StringRAL;
      MaxDocumentSize: Int64 = 0;
      MaxTokenSize: Integer = 0;
      MaxDepth: Integer = RALJSONDefaultMaxDepth
    ): TRALJSON; overload; static;
    { Parses UTF-8 bytes; 0 limits mean none, and MaxDepth starts at
      RALJSONDefaultMaxDepth. The caller frees the result. }
    class function ParseJSON(const Bytes: TBytes;
      MaxDocumentSize: Int64 = 0;
      MaxTokenSize: Integer = 0;
      MaxDepth: Integer = RALJSONDefaultMaxDepth
    ): TRALJSON; overload; static;
    { Parses the whole stream, from its start whatever its position (the 1.x
      contract); LoadFromStream parses only the rest. 0 limits mean none, and
      MaxDepth starts at RALJSONDefaultMaxDepth. The caller frees the result. }
    class function ParseJSON(Stream: TStream;
      MaxDocumentSize: Int64 = 0;
      MaxTokenSize: Integer = 0;
      MaxDepth: Integer = RALJSONDefaultMaxDepth
    ): TRALJSON; overload; static;
    /// The value as compact JSON text.
    function ToJSON: StringRAL; virtual; abstract;

    /// The value as an array; raises for any other kind.
    property AsArray: TRALJSONArray read GetAsArray;
    /// The value as a boolean; raises when it cannot be read as one.
    property AsBoolean: Boolean read ReadBoolean;
    /// The value as an integer; raises when it cannot be read as one.
    property AsInt64: Int64 read ReadInt64;
    /// The value as a number; raises when it cannot be read as one.
    property AsNumber: Double read ReadNumber;
    /// The value as an object; raises for any other kind.
    property AsObject: TRALJSONObject read GetAsObject;
    { The value as text: a string as it is, null (or a nil value, such as a member
      Get did not find) empty, anything else its JSON. }
    property AsString: StringRAL read ReadString;
    /// Whether the value is null or nil.
    property IsNull: Boolean read GetIsNull;
    /// The kind of the value.
    property Kind: TRALJSONKind read GetKind;
  end;

  /// Compatibility name for values returned by ParseJSON and Get.
  TRALJSONValue = TRALJSON;

  /// A JSON object: names and values in insertion order.
  TRALJSONObject = class(TRALJSON)
  private
    { The slots of the hash index of the names, each a member position plus one
      (0 is empty); nil while the object has few members. }
    FIndex: array of Integer;
    /// The member names, as many in use as there are values.
    FNames: array of StringRAL;
    /// The member values, owned.
    FValues: TObjectList;

    /// Adds a member the parser checked already.
    procedure AddParsed(
      const Name: StringRAL;
      Value: TRALJSON
    );
    function GetCount: Integer;
    function GetItem(Index: Integer): TRALJSON;
    function GetValue(const Name: StringRAL): TRALJSON;
    /// The position of the member Name, or -1.
    function IndexOf(const Name: StringRAL): Integer;
    /// Puts the member at Index into the name index.
    procedure IndexMember(Index: Integer);
    /// Builds the name index anew for Capacity members, or drops it for a few.
    procedure Reindex(Capacity: Integer);
  protected
    function GetKind: TRALJSONKind; override;
  public
    constructor Create;
    destructor Destroy; override;

    /// Adds a value under Name; the object owns it. Returns Self.
    function Add(const Name: StringRAL; Value: TRALJSON): TRALJSONObject; overload;
    /// Adds a string under Name. Returns Self.
    function Add(const Name, Value: StringRAL): TRALJSONObject; overload;
    /// Adds an integer under Name. Returns Self.
    function Add(const Name: StringRAL; Value: Int64): TRALJSONObject; overload;
    /// Adds an integer under Name. Returns Self.
    function Add(const Name: StringRAL; Value: Integer): TRALJSONObject; overload;
    /// Adds a number under Name. Returns Self.
    function Add(const Name: StringRAL; Value: Double): TRALJSONObject; overload;
    /// Adds a boolean under Name. Returns Self.
    function Add(const Name: StringRAL; Value: Boolean): TRALJSONObject; overload;
    /// Adds null under Name. Returns Self.
    function Add(const Name: StringRAL): TRALJSONObject; overload;
    /// Transfers ownership to the caller; returns nil when absent.
    function Extract(const Name: StringRAL): TRALJSON;
    /// The value of Name, or nil.
    function Find(const Name: StringRAL): TRALJSON;
    /// Returned values remain owned by this container.
    function Get(const Name: StringRAL): TRALJSON; overload;
    /// The value at Index.
    function Get(Index: Integer): TRALJSON; overload;
    function GetName(Index: Integer): StringRAL;
    function ToJSON: StringRAL; override;

    /// Number of members.
    property Count: Integer read GetCount;
    /// The value at Index.
    property Items[Index: Integer]: TRALJSON read GetItem;
    /// The name at Index.
    property Names[Index: Integer]: StringRAL read GetName;
    /// The value of Name; raises when there is none.
    property Values[const Name: StringRAL]: TRALJSON read GetValue; default;
  end;

  /// A JSON array.
  TRALJSONArray = class(TRALJSON)
  private
    /// The values, owned.
    FValues: TObjectList;

    function GetCount: Integer;
    function GetItem(Index: Integer): TRALJSON;
  protected
    function GetKind: TRALJSONKind; override;
  public
    constructor Create;
    destructor Destroy; override;

    /// Appends a value; the array owns it. Returns Self.
    function Add(Value: TRALJSON): TRALJSONArray; overload;
    /// Appends a string. Returns Self.
    function Add(const Value: StringRAL): TRALJSONArray; overload;
    /// Appends an integer. Returns Self.
    function Add(Value: Int64): TRALJSONArray; overload;
    /// Appends an integer. Returns Self.
    function Add(Value: Integer): TRALJSONArray; overload;
    /// Appends a number. Returns Self.
    function Add(Value: Double): TRALJSONArray; overload;
    /// Appends a boolean. Returns Self.
    function Add(Value: Boolean): TRALJSONArray; overload;
    /// Appends null. Returns Self.
    function Add: TRALJSONArray; overload;
    /// Removes the value at Index and frees it.
    procedure Delete(Index: Integer);
    /// Returned values remain owned by this container.
    function Get(Index: Integer): TRALJSON;
    { Puts Value at Index, the values from there one place on (Count appends); the
      array owns it once it returns, nil is null. }
    procedure Insert(Index: Integer; Value: TRALJSON);
    function ToJSON: StringRAL; override;

    /// Number of values.
    property Count: Integer read GetCount;
    /// The value at Index.
    property Items[Index: Integer]: TRALJSON read GetItem; default;
  end;

  /// A JSON string.
  TRALJSONString = class(TRALJSON)
  private
    FValue: StringRAL;
  protected
    function GetAsString: StringRAL; override;
    function GetKind: TRALJSONKind; override;
  public
    /// A string of Value.
    constructor Create(const Value: StringRAL);

    function ToJSON: StringRAL; override;

    /// The string.
    property Value: StringRAL read FValue;
  end;

  /// A JSON number, kept as its text.
  TRALJSONNumber = class(TRALJSON)
  private
    FValue: StringRAL;
  protected
    function GetAsInt64: Int64; override;
    function GetAsNumber: Double; override;
    function GetKind: TRALJSONKind; override;
  public
    /// Value retains the exact JSON number, without rounding large integers.
    constructor Create(const Value: StringRAL);

    function ToJSON: StringRAL; override;

    /// The number as written.
    property Value: StringRAL read FValue;
  end;

  /// A JSON boolean.
  TRALJSONBoolean = class(TRALJSON)
  private
    FValue: Boolean;
  protected
    function GetAsBoolean: Boolean; override;
    function GetKind: TRALJSONKind; override;
  public
    /// A boolean of Value.
    constructor Create(Value: Boolean);

    function ToJSON: StringRAL; override;

    /// The boolean.
    property Value: Boolean read FValue;
  end;

  /// JSON null.
  TRALJSONNull = class(TRALJSON)
  protected
    function GetKind: TRALJSONKind; override;
  public
    function ToJSON: StringRAL; override;
  end;

  /// The kind of the token the parser is reading.
  TRALJSONTokenKind = (rjtkNone, rjtkString, rjtkNumber, rjtkLiteral);
  /// What the parser expects next inside a container.
  TRALJSONExpectation = (
    rjeObjectKeyOrEnd,
    rjeObjectKey,
    rjeObjectColon,
    rjeObjectValue,
    rjeObjectCommaOrEnd,
    rjeArrayValueOrEnd,
    rjeArrayValue,
    rjeArrayCommaOrEnd
  );

  /// One open container of the parser.
  TRALJSONParserFrame = record
    /// The container.
    Container: TRALJSON;
    /// What comes next in it.
    Expectation: TRALJSONExpectation;
    /// The name of the member being read.
    MemberName: StringRAL;
  end;

  { Feed UTF-8 bytes through Update; Finish transfers the root to the caller.
    Reset is required after Finish or a parsing error. No input block is retained. }
  TRALJSONParser = class
  private
    /// Bytes of a UTF-8 BOM matched at the start.
    FBOMLength: Integer;
    /// Containers open.
    FDepth: Integer;
    /// Whether the last byte of a string was a backslash.
    FEscaped: Boolean;
    /// Whether parsing failed; Reset is needed.
    FFailed: Boolean;
    /// Whether Finish ran; Reset is needed.
    FFinished: Boolean;
    /// The containers open.
    FFrames: array of TRALJSONParserFrame;
    /// The literal (true, false, null) being matched.
    FLiteral: RawByteString;
    FMaxDepth: Integer;
    FMaxDocumentSize: Int64;
    FMaxTokenSize: Integer;
    /// The root value.
    FRoot: TRALJSON;
    /// The token being read.
    FToken: RawByteString;
    /// Whether the string token has an escape.
    FTokenHasEscape: Boolean;
    /// Whether the string token is ASCII only.
    FTokenIsASCII: Boolean;
    /// The kind of the token being read.
    FTokenKind: TRALJSONTokenKind;
    /// Bytes of the token being read.
    FTokenLength: Integer;
    FTotalBytes: Int64;

    /// Puts a value into the container open, or makes it the root.
    procedure AddValue(Value: TRALJSON);
    /// Appends a byte to the token, within MaxTokenSize.
    procedure AppendToken(Value: Byte);
    /// Raises when a limit changes while parsing.
    procedure CheckLimitChange;
    /// Closes the container open.
    procedure CloseContainer(IsObject: Boolean);
    /// Turns the token read into a value or a member name.
    procedure CompleteToken;
    /// Takes one byte of the input.
    procedure Consume(Value: Byte);
    /// Raises after Finish or a failure.
    procedure EnsureActive;
    /// Raises the coded error with the input position and optional formatted detail.
    procedure Fail(AErrorCode: Integer; const Detail: string = '');
    procedure SetMaxDepth(Value: Integer);
    procedure SetMaxDocumentSize(Value: Int64);
    procedure SetMaxTokenSize(Value: Integer);
    /// Opens an object or an array, within MaxDepth.
    procedure StartContainer(IsObject: Boolean);
    /// The token as text, escapes decoded.
    function TokenText(
      Start: Integer;
      Count: Integer
    ): StringRAL;
  public
    { Creates a parser with its limits (0: none); MaxDepth starts at
      RALJSONDefaultMaxDepth. }
    constructor Create(
      MaxDocumentSize: Int64 = 0;
      MaxTokenSize: Integer = 0;
      MaxDepth: Integer = RALJSONDefaultMaxDepth
    );
    destructor Destroy; override;

    /// Ends the input and returns the root; the caller frees it.
    function Finish: TRALJSON;
    /// Clears the parser for a new document.
    procedure Reset;
    /// Parses Count bytes of Buffer.
    procedure Update(
      const Buffer;
      Count: NativeInt
    ); overload;
    /// Parses the bytes of a string.
    procedure Update(const Bytes: RawByteString); overload;

    { Deepest nesting, RALJSONDefaultMaxDepth unless the constructor was given
      another; zero disables the limit. Configure before Update or after Reset. }
    property MaxDepth: Integer read FMaxDepth write SetMaxDepth;
    /// Zero disables a limit. Configure before Update or after Reset.
    property MaxDocumentSize: Int64 read FMaxDocumentSize write SetMaxDocumentSize;
    { Longest token, in bytes; zero disables the limit. Configure before Update or after
      Reset. }
    property MaxTokenSize: Integer read FMaxTokenSize write SetMaxTokenSize;
    /// Bytes parsed so far.
    property TotalBytes: Int64 read FTotalBytes;
  end;

implementation

uses
  Math, RTLConsts;

type
  /// Grow geometrically rather than copying an entire container for each item.
  TRALJSONTextBuffer = record
    /// The buffer.
    Text: StringRAL;
    /// Characters used.
    Count: Integer;
    /// Appends Value.
    procedure Append(const Value: StringRAL);
    /// Appends Size bytes of Source.
    procedure AppendBuffer(const Source; Size: Integer);
    /// Appends one byte.
    procedure AppendByte(Value: Byte);
    /// The text appended; the buffer is left empty.
    function Finish: StringRAL;
    /// Makes room for Needed bytes in all.
    procedure Grow(Needed: Integer);
  end;

  /// A container being written and the index of its next child.
  TRALJSONWriteFrame = record
    /// The container.
    Container: TRALJSON;
    /// The child to write next.
    Index: Integer;
  end;

  /// Reads the tokens of a JSON text held whole.
  TRALJSONTokenReader = class
  private
    /// The position in FText.
    FPosition: Integer;
    /// The text read.
    FText: UnicodeString;

    /// Takes Value; raises when the text has something else.
    procedure Expect(Value: WideChar);
    /// Raises the coded error with the input position and optional formatted detail.
    procedure Fail(AErrorCode: Integer; const Detail: string = '');
    /// The next character, not taken.
    function Peek: WideChar;
    /// Reads the four hex digits of a \u escape.
    function ReadHex: Word;
    /// Reads a quoted string, escapes decoded.
    function ReadString: StringRAL;
  public
    /// A reader of Text.
    constructor Create(const Text: UnicodeString);
  end;

/// Raises unless Value is a JSON number.
procedure ValidateJSONNumber(const Value: StringRAL);
var
  Position: Integer;

  function Peek: AnsiChar;
  begin
    if Position > Length(Value) then
      Result := #0
    else
      Result := Value[Position];
  end;

  procedure ReadDigits;
  begin
    if (Peek < '0') or (Peek > '9') then
      raise ERALException.Create(ecJSONMissingNumberDigits);
    repeat
      Inc(Position);
    until (Peek < '0') or (Peek > '9');
  end;

begin
  Position := 1;
  if Peek = '-' then
    Inc(Position);
  if Peek = '0' then
    Inc(Position)
  else
  begin
    if (Peek < '1') or (Peek > '9') then
      raise ERALException.Create(ecJSONInvalidNumber);
    ReadDigits;
  end;
  if Peek = '.' then
  begin
    Inc(Position);
    ReadDigits;
  end;
  if (Peek = 'e') or (Peek = 'E') then
  begin
    Inc(Position);
    if (Peek = '+') or (Peek = '-') then
      Inc(Position);
    ReadDigits;
  end;
  if Position <= Length(Value) then
    raise ERALException.Create(ecJSONInvalidNumber);
end;

/// UTF-16 text as StringRAL.
function NativeText(const Text: UnicodeString): StringRAL;
begin
  Result := UTF8Encode(Text);
end;

/// CountBytes bytes of UTF-8 from Start as UTF-16; raises for invalid UTF-8.
function DecodeUTF8Range(
  const Bytes: RawByteString;
  Start: Integer;
  CountBytes: Integer
): UnicodeString;
var
  I: Integer;
  Last: Integer;
  J: Integer;
  Count: Integer;
  Written: Integer;
  First: Cardinal;
  CodePoint: Cardinal;
  Minimum: Cardinal;
  NextByte: Cardinal;
begin
  SetLength(Result, CountBytes);
  Last := Start + CountBytes - 1;
  I := Start;
  Written := 0;
  while I <= Last do
  begin
    First := Ord(Bytes[I]);
    Inc(I);
    Count := 0;
    Minimum := 0;
    if First < $80 then
      CodePoint := First
    else if (First >= $C2) and (First <= $DF) then
    begin
      Count := 1;
      CodePoint := First and $1F;
      Minimum := $80;
    end
    else if (First >= $E0) and (First <= $EF) then
    begin
      Count := 2;
      CodePoint := First and $0F;
      Minimum := $800;
    end
    else if (First >= $F0) and (First <= $F4) then
    begin
      Count := 3;
      CodePoint := First and $07;
      Minimum := $10000;
    end
    else
      raise ERALException.Create(ecUTF8InvalidLeadingByte);
    for J := 1 to Count do
    begin
      if I > Last then
        raise ERALException.Create(ecUTF8IncompleteSequence);
      NextByte := Ord(Bytes[I]);
      Inc(I);
      if (NextByte < $80) or (NextByte > $BF) then
        raise ERALException.Create(ecUTF8InvalidContinuationByte);
      CodePoint := (CodePoint shl 6) or (NextByte and $3F);
    end;
    if (CodePoint < Minimum) or (CodePoint > $10FFFF) or
       ((CodePoint >= $D800) and (CodePoint <= $DFFF)) then
      raise ERALException.Create(ecUTF8InvalidCodePoint);
    Inc(Written);
    if CodePoint < $10000 then
      Result[Written] := WideChar(CodePoint)
    else
    begin
      CodePoint := CodePoint - $10000;
      Result[Written] := WideChar($D800 or (CodePoint shr 10));
      Inc(Written);
      Result[Written] := WideChar($DC00 or (CodePoint and $3FF));
    end;
  end;
  SetLength(Result, Written);
end;

procedure TRALJSONTextBuffer.Grow(Needed: Integer);
var
  Capacity: Integer;
begin
  Capacity := Length(Text);
  if Capacity < 256 then
    Capacity := 256;
  while Capacity < Needed do
    if Capacity > MaxInt div 2 then
      Capacity := Needed
    else
      Capacity := Capacity * 2;
  SetLength(Text, Capacity);
end;

procedure TRALJSONTextBuffer.AppendBuffer(const Source; Size: Integer);
begin
  if Size <= 0 then
    Exit;
  if Size > MaxInt - Count then
    raise EIntOverflow.Create('JSON output is too large.');
  if Count + Size > Length(Text) then
    Grow(Count + Size);
  { through the pointer: the buffer owns Text alone until Finish hands it over }
  Move(Source, (PAnsiChar(Pointer(Text)) + Count)^, Size);
  Inc(Count, Size);
end;

procedure TRALJSONTextBuffer.Append(const Value: StringRAL);
begin
  if Value <> '' then
    AppendBuffer(Pointer(Value)^, Length(Value));
end;

procedure TRALJSONTextBuffer.AppendByte(Value: Byte);
begin
  if Count = MaxInt then
    raise EIntOverflow.Create('JSON output is too large.');
  if Count = Length(Text) then
    Grow(Count + 1);
  (PAnsiChar(Pointer(Text)) + Count)^ := AnsiChar(Value);
  Inc(Count);
end;

function TRALJSONTextBuffer.Finish: StringRAL;
begin
  SetLength(Text, Count);
  Result := Text;
  Text := '';
  Count := 0;
end;

{ The position after the UTF-8 sequence that starts at Index (a byte of $80 or
  more), never past Last; raises for invalid UTF-8, as DecodeUTF8Range does. }
function UTF8SequenceEnd(
  const Bytes: RawByteString;
  Index: Integer;
  Last: Integer
): Integer;
var
  J: Integer;
  Count: Integer;
  First: Cardinal;
  CodePoint: Cardinal;
  Minimum: Cardinal;
  NextByte: Cardinal;
begin
  First := Ord(Bytes[Index]);
  Inc(Index);
  if (First >= $C2) and (First <= $DF) then
  begin
    Count := 1;
    CodePoint := First and $1F;
    Minimum := $80;
  end
  else if (First >= $E0) and (First <= $EF) then
  begin
    Count := 2;
    CodePoint := First and $0F;
    Minimum := $800;
  end
  else if (First >= $F0) and (First <= $F4) then
  begin
    Count := 3;
    CodePoint := First and $07;
    Minimum := $10000;
  end
  else
    raise ERALException.Create(ecUTF8InvalidLeadingByte);
  for J := 1 to Count do
  begin
    if Index > Last then
      raise ERALException.Create(ecUTF8IncompleteSequence);
    NextByte := Ord(Bytes[Index]);
    Inc(Index);
    if (NextByte < $80) or (NextByte > $BF) then
      raise ERALException.Create(ecUTF8InvalidContinuationByte);
    CodePoint := (CodePoint shl 6) or (NextByte and $3F);
  end;
  if (CodePoint < Minimum) or (CodePoint > $10FFFF) or
     ((CodePoint >= $D800) and (CodePoint <= $DFFF)) then
    raise ERALException.Create(ecUTF8InvalidCodePoint);
  Result := Index;
end;

{ Raises unless the CountBytes bytes of Bytes from Start are valid UTF-8,
  checked where they are: valid text decoded to UTF-16 and encoded again is the
  same bytes, so nothing is built to know it. }
procedure ValidateUTF8Range(
  const Bytes: RawByteString;
  Start: Integer;
  CountBytes: Integer
);
var
  I: Integer;
  Last: Integer;
begin
  I := Start;
  Last := Start + CountBytes - 1;
  while I <= Last do
    if Ord(Bytes[I]) < $80 then
      Inc(I)
    else
      I := UTF8SequenceEnd(Bytes, I, Last);
end;

{ Appends Text as a quoted, escaped JSON string, straight over its UTF-8 bytes:
  only '"', '\' and the controls are escaped, and they are ASCII. Raises for
  invalid UTF-8. }
procedure AppendQuoted(var Buffer: TRALJSONTextBuffer; const Text: StringRAL);
const
  HexDigits: array[0..15] of AnsiChar = '0123456789ABCDEF';
var
  Source: PAnsiChar;
  I: Integer;
  Last: Integer;
  Run: Integer;
  Value: Byte;
  Escape: array[0..5] of AnsiChar;
begin
  Source := PAnsiChar(Pointer(Text));
  Last := Length(Text);
  Buffer.AppendByte(Ord('"'));
  Run := 1;
  I := 1;
  while I <= Last do
  begin
    Value := Ord(Text[I]);
    if Value >= $80 then
      I := UTF8SequenceEnd(Text, I, Last)
    else if (Value < 32) or (Value = Ord('"')) or (Value = Ord('\')) then
    begin
      if I > Run then
        Buffer.AppendBuffer(Source[Run - 1], I - Run);
      Escape[0] := '\';
      if Value < 32 then
      begin
        Escape[1] := 'u';
        Escape[2] := '0';
        Escape[3] := '0';
        Escape[4] := HexDigits[Value shr 4];
        Escape[5] := HexDigits[Value and 15];
        Buffer.AppendBuffer(Escape[0], 6);
      end
      else
      begin
        Escape[1] := AnsiChar(Value);
        Buffer.AppendBuffer(Escape[0], 2);
      end;
      Inc(I);
      Run := I;
    end
    else
      Inc(I);
  end;
  if Last >= Run then
    Buffer.AppendBuffer(Source[Run - 1], Last - Run + 1);
  Buffer.AppendByte(Ord('"'));
end;

/// Text as a quoted, escaped JSON string.
function QuoteText(const Text: StringRAL): StringRAL;
var
  I: Integer;
  Buffer: TRALJSONTextBuffer;
begin
  for I := 1 to Length(Text) do
    if (Ord(Text[I]) < 32) or (Ord(Text[I]) >= 128) or
       (Text[I] = '"') or (Text[I] = '\') then
    begin
      Buffer.Count := 0;
      Buffer.Grow(Length(Text) + 16);
      AppendQuoted(Buffer, Text);
      Result := Buffer.Finish;
      Exit;
    end;
  Result := '"' + Text + '"';
end;

class function TRALJSON.DecodeUTF8(const Bytes: RawByteString): StringRAL;
begin
  ValidateUTF8Range(Bytes, 1, Length(Bytes));
  { the bytes copied, never assigned: a RawByteString may carry another code
    page, which the assignment would convert from }
  SetLength(Result, Length(Bytes));
  if Bytes <> '' then
    Move(Pointer(Bytes)^, Pointer(Result)^, Length(Bytes));
end;

class function TRALJSON.EncodeUTF8(const Text: StringRAL): RawByteString;
begin
  ValidateUTF8Range(Text, 1, Length(Text));
  Result := Text;
end;

class function TRALJSON.ParseJSON(const Text: StringRAL;
  MaxDocumentSize: Int64;
  MaxTokenSize: Integer;
  MaxDepth: Integer
): TRALJSON;
var
  Parser: TRALJSONParser;
  Bytes: RawByteString;
begin
  Bytes := RawByteString(Text);
  Parser := TRALJSONParser.Create(MaxDocumentSize, MaxTokenSize, MaxDepth);
  try
    Parser.Update(Bytes);
    Result := Parser.Finish;
  finally
    Parser.Free;
  end;
end;

class function TRALJSON.ParseJSON(const Bytes: TBytes;
  MaxDocumentSize: Int64;
  MaxTokenSize: Integer;
  MaxDepth: Integer
): TRALJSON;
var
  Parser: TRALJSONParser;
begin
  Parser := TRALJSONParser.Create(MaxDocumentSize, MaxTokenSize, MaxDepth);
  try
    if Length(Bytes) > 0 then
      Parser.Update(Bytes[0], Length(Bytes));
    Result := Parser.Finish;
  finally
    Parser.Free;
  end;
end;

class function TRALJSON.ParseJSON(Stream: TStream;
  MaxDocumentSize: Int64;
  MaxTokenSize: Integer;
  MaxDepth: Integer
): TRALJSON;
begin
  if Stream <> nil then
    Stream.Position := 0;
  Result := LoadFromStream(Stream, MaxDocumentSize, MaxTokenSize, MaxDepth);
end;

class function TRALJSON.LoadFromStream(Stream: TStream;
  MaxDocumentSize: Int64;
  MaxTokenSize: Integer;
  MaxDepth: Integer
): TRALJSON;
var
  Buffer: array[0..8191] of Byte;
  Count: Integer;
  Parser: TRALJSONParser;
begin
  if Stream = nil then
    raise ERALException.Create(ecJSONStreamRequired);
  Parser := TRALJSONParser.Create(MaxDocumentSize, MaxTokenSize, MaxDepth);
  try
    repeat
      Count := Stream.Read(Buffer, SizeOf(Buffer));
      if Count < 0 then
        raise ERALException.Create(ecJSONStreamReadFailed);
      if Count = 0 then
        Break;
      Parser.Update(Buffer, Count);
    until False;
    Result := Parser.Finish;
  finally
    Parser.Free;
  end;
end;

/// Value trimmed, raising unless it is a JSON number.
function ConversionNumberText(const Value: StringRAL): StringRAL;
begin
  Result := Trim(Value);
  try
    ValidateJSONNumber(Result);
  except
    on E: ERALException do
      raise ERALException.Create(ecJSONStringToNumber);
  end;
end;

/// Value read as a number, with '.'.
function ConversionDouble(const Value: StringRAL): Double;
var
  Text: StringRAL;
  Settings: TFormatSettings;
begin
  Text := ConversionNumberText(Value);
  {$IFDEF FPC}
  Settings := DefaultFormatSettings;
  {$ELSE}
  Settings := TFormatSettings.Create;
  {$ENDIF}
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  if not TryStrToFloat(Text, Result, Settings) then
    raise ERALException.Create(ecJSONValueDoubleRange);
  if IsNan(Result) or IsInfinite(Result) then
    raise ERALException.Create(ecJSONValueDoubleRange);
end;

/// Value read as a boolean: true/false or a number.
function ConversionBoolean(const Value: StringRAL): Boolean;
var
  Text: StringRAL;
  I: Integer;
begin
  Text := Trim(Value);
  if SameText(Text, 'true') then
    Exit(True);
  if SameText(Text, 'false') then
    Exit(False);
  Text := ConversionNumberText(Text);
  { Inspect the mantissa, without losing precision or overflowing Double. }
  Result := False;
  for I := 1 to Length(Text) do
  begin
    if (Text[I] = 'e') or (Text[I] = 'E') then
      Break;
    if (Text[I] >= '1') and (Text[I] <= '9') then
      Exit(True);
  end;
end;

function TRALJSON.ReadBoolean: Boolean;
begin
  if Self = nil then
    raise ERALException.Create(ecJSONValueToBoolean);
  Result := GetAsBoolean;
end;

function TRALJSON.ReadInt64: Int64;
begin
  if Self = nil then
    raise ERALException.Create(ecJSONValueToInt64);
  Result := GetAsInt64;
end;

function TRALJSON.ReadNumber: Double;
begin
  if Self = nil then
    raise ERALException.Create(ecJSONValueToNumber);
  Result := GetAsNumber;
end;

function TRALJSON.ReadString: StringRAL;
begin
  if Self = nil then
    Result := ''
  else
    Result := GetAsString;
end;

function TRALJSON.GetAsString: StringRAL;
begin
  case Kind of
    rjkObject, rjkArray, rjkNumber, rjkBoolean:
      Result := ToJSON;
    rjkNull:
      Result := '';
  else
    raise ERALException.Create(ecJSONValueToString);
  end;
end;

function TRALJSON.GetAsNumber: Double;
begin
  case Kind of
    rjkString:
      Result := ConversionDouble(AsString);
    rjkBoolean:
      Result := Ord(AsBoolean);
  else
    raise ERALException.Create(ecJSONValueToNumber);
  end;
end;

function TRALJSON.GetAsInt64: Int64;
var
  Text: StringRAL;
begin
  case Kind of
    rjkString:
      begin
        Text := ConversionNumberText(AsString);
        if not TryStrToInt64(Text, Result) then
          raise ERALException.Create(ecJSONStringNotInt64);
      end;
    rjkBoolean:
      Result := Ord(AsBoolean);
  else
    raise ERALException.Create(ecJSONValueToInt64);
  end;
end;

function TRALJSON.GetAsBoolean: Boolean;
begin
  case Kind of
    rjkString, rjkNumber:
      Result := ConversionBoolean(AsString);
  else
    raise ERALException.Create(ecJSONValueToBoolean);
  end;
end;

function TRALJSON.GetAsObject: TRALJSONObject;
begin
  if not (Self is TRALJSONObject) then
    raise ERALException.Create(ecJSONValueNotObject);
  Result := TRALJSONObject(Self);
end;

function TRALJSON.GetAsArray: TRALJSONArray;
begin
  if not (Self is TRALJSONArray) then
    raise ERALException.Create(ecJSONValueNotArray);
  Result := TRALJSONArray(Self);
end;

function TRALJSON.GetIsNull: Boolean;
begin
  Result := (Self = nil) or (Kind = rjkNull);
end;

function TRALJSON.AsInteger: Int64;
begin
  if (Self = nil) or IsNull then
    Result := -1
  else
    try
      Result := AsInt64;
    except
      on E: ERALException do Result := -1;
    end;
end;

function TRALJSON.AsFloat: Double;
begin
  if (Self = nil) or IsNull then
    Result := -1
  else
    try
      Result := AsNumber;
    except
      on E: ERALException do Result := -1;
    end;
end;

function TRALJSON.AsValue: Variant;
begin
  if (Self = nil) or IsNull then
    Result := Variants.Null
  else
    Result := AsString;
end;

function TRALJSON.JsonType: TRALJSONType;
begin
  Result := rjtString;
  if Self = nil then
    Exit;
  case Kind of
    rjkObject: Result := rjtObject;
    rjkArray: Result := rjtArray;
    rjkNumber: Result := rjtNumber;
    rjkBoolean: Result := rjtBoolean;
  end;
end;

/// The JSON text of a double: the shortest that reads back the same.
function JSONFloatText(Value: Double): StringRAL;
var
  Settings: TFormatSettings;
begin
  {$IFDEF FPC}
  Settings := DefaultFormatSettings;
  {$ELSE}
  Settings := TFormatSettings.Create;
  {$ENDIF}
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  Result := FloatToStr(Value, Settings);
end;

function TRALJSONObject.Add(const Name: StringRAL; const Value: StringRAL): TRALJSONObject;
var
  Child: TRALJSON;
begin
  Child := TRALJSONString.Create(Value);
  try
    Result := Add(Name, Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONObject.Add(const Name: StringRAL; Value: Int64): TRALJSONObject;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNumber.Create(IntToStr(Value));
  try
    Result := Add(Name, Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONObject.Add(const Name: StringRAL; Value: Integer): TRALJSONObject;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNumber.Create(IntToStr(Value));
  try
    Result := Add(Name, Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONObject.Add(const Name: StringRAL; Value: Double): TRALJSONObject;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNumber.Create(JSONFloatText(Value));
  try
    Result := Add(Name, Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONObject.Add(const Name: StringRAL; Value: Boolean): TRALJSONObject;
var
  Child: TRALJSON;
begin
  Child := TRALJSONBoolean.Create(Value);
  try
    Result := Add(Name, Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONObject.Add(const Name: StringRAL): TRALJSONObject;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNull.Create;
  try
    Result := Add(Name, Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONArray.Add(const Value: StringRAL): TRALJSONArray;
var
  Child: TRALJSON;
begin
  Child := TRALJSONString.Create(Value);
  try
    Result := Add(Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONArray.Add(Value: Int64): TRALJSONArray;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNumber.Create(IntToStr(Value));
  try
    Result := Add(Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONArray.Add(Value: Integer): TRALJSONArray;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNumber.Create(IntToStr(Value));
  try
    Result := Add(Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONArray.Add(Value: Double): TRALJSONArray;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNumber.Create(JSONFloatText(Value));
  try
    Result := Add(Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONArray.Add(Value: Boolean): TRALJSONArray;
var
  Child: TRALJSON;
begin
  Child := TRALJSONBoolean.Create(Value);
  try
    Result := Add(Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONArray.Add: TRALJSONArray;
var
  Child: TRALJSON;
begin
  Child := TRALJSONNull.Create;
  try
    Result := Add(Child);
  except
    Child.Free;
    raise;
  end;
end;

function TRALJSONObject.Get(const Name: StringRAL): TRALJSON;
begin
  if Self = nil then
    Result := nil
  else
    Result := Find(Name);
end;

function TRALJSONObject.Get(Index: Integer): TRALJSON;
begin
  if Self = nil then
    Result := nil
  else
    Result := Items[Index];
end;

function TRALJSONArray.Get(Index: Integer): TRALJSON;
begin
  if Self = nil then
    Result := nil
  else
    Result := Items[Index];
end;

/// The values of a container, or nil for any other value.
function ChildrenOf(Value: TObject): TObjectList;
begin
  if Value is TRALJSONObject then
    Result := TRALJSONObject(Value).FValues
  else if Value is TRALJSONArray then
    Result := TRALJSONArray(Value).FValues
  else
    Result := nil;
end;

/// Moves the values of List to the end of Pending, leaving List empty and unowning.
procedure TakeChildren(List: TObjectList; Pending: TList);
var
  I: Integer;
begin
  if (List = nil) or (List.Count = 0) then
    Exit;
  for I := 0 to List.Count - 1 do
    Pending.Add(List[I]);
  List.OwnsObjects := False;
  List.Clear;
end;

{ Frees List and the values it owns, the containers among them taken apart
  first so that no destructor recurses: a document nested a million levels
  deep is freed on a list, not on the stack. }
procedure FreeJSONValues(List: TObjectList);
var
  Pending: TList;
  Item: TObject;
  I: Integer;
begin
  if List = nil then
    Exit;
  for I := 0 to List.Count - 1 do
    if ChildrenOf(List[I]) <> nil then
    begin
      Pending := TList.Create;
      try
        TakeChildren(List, Pending);
        while Pending.Count > 0 do
        begin
          Item := TObject(Pending[Pending.Count - 1]);
          Pending.Delete(Pending.Count - 1);
          TakeChildren(ChildrenOf(Item), Pending);
          Item.Free;
        end;
      finally
        Pending.Free;
      end;
      Break;
    end;
  List.Free;
end;

{ Appends the JSON of Root to Buffer, walking the containers with a stack of
  its own instead of recursion: no depth overflows the thread's stack, and
  every value is written once, into the one buffer. }
procedure AppendJSON(Root: TRALJSON; var Buffer: TRALJSONTextBuffer);
const
  TrueText: StringRAL = 'true';
  FalseText: StringRAL = 'false';
  NullText: StringRAL = 'null';
var
  Frames: array of TRALJSONWriteFrame;
  Depth: Integer;
  Value: TRALJSON;
  Children: TObjectList;
  Index: Integer;
begin
  Frames := nil;
  Depth := 0;
  Value := Root;
  repeat
    Children := ChildrenOf(Value);
    if Children <> nil then
    begin
      if Value is TRALJSONObject then
        Buffer.AppendByte(Ord('{'))
      else
        Buffer.AppendByte(Ord('['));
      if Children.Count = 0 then
      begin
        if Value is TRALJSONObject then
          Buffer.AppendByte(Ord('}'))
        else
          Buffer.AppendByte(Ord(']'));
      end
      else
      begin
        if Depth = Length(Frames) then
          SetLength(Frames, Depth * 2 + 16);
        Frames[Depth].Container := Value;
        Frames[Depth].Index := 0;
        Inc(Depth);
      end;
    end
    else if Value.ClassType = TRALJSONString then
      AppendQuoted(Buffer, TRALJSONString(Value).FValue)
    else if Value.ClassType = TRALJSONNumber then
      Buffer.Append(TRALJSONNumber(Value).FValue)
    else if Value.ClassType = TRALJSONBoolean then
    begin
      if TRALJSONBoolean(Value).FValue then
        Buffer.Append(TrueText)
      else
        Buffer.Append(FalseText);
    end
    else if Value.ClassType = TRALJSONNull then
      Buffer.Append(NullText)
    else
      Buffer.Append(Value.ToJSON);

    { the next value: the next child of the innermost open container, closing
      every container that has none left }
    Value := nil;
    while Depth > 0 do
    begin
      Children := ChildrenOf(Frames[Depth - 1].Container);
      Index := Frames[Depth - 1].Index;
      if Index < Children.Count then
      begin
        if Index > 0 then
          Buffer.AppendByte(Ord(','));
        if Frames[Depth - 1].Container is TRALJSONObject then
        begin
          AppendQuoted(Buffer, TRALJSONObject(Frames[Depth - 1].Container).FNames[Index]);
          Buffer.AppendByte(Ord(':'));
        end;
        Value := TRALJSON(Children[Index]);
        Frames[Depth - 1].Index := Index + 1;
        Break;
      end;
      if Frames[Depth - 1].Container is TRALJSONObject then
        Buffer.AppendByte(Ord('}'))
      else
        Buffer.AppendByte(Ord(']'));
      Frames[Depth - 1].Container := nil;
      Dec(Depth);
    end;
  until Value = nil;
end;

const
  /// Members above which an object keeps a hash index of its names.
  cJSONIndexAbove = 8;

{ FNV-1a of the bytes of Name, for the name index. The 32-bit arithmetic
  wraps: overflow and range checks are off for this one function }
{$IFOPT Q+}{$DEFINE RALJSON_Q}{$Q-}{$ENDIF}
{$IFOPT R+}{$DEFINE RALJSON_R}{$R-}{$ENDIF}
function NameHash(const Name: StringRAL): Cardinal;
var
  Cursor: PByte;
  I: Integer;
begin
  Result := 2166136261;
  Cursor := PByte(Pointer(Name));
  for I := 1 to Length(Name) do
  begin
    Result := (Result xor Cursor^) * Cardinal(16777619);
    Inc(Cursor);
  end;
end;
{$IFDEF RALJSON_Q}{$Q+}{$UNDEF RALJSON_Q}{$ENDIF}
{$IFDEF RALJSON_R}{$R+}{$UNDEF RALJSON_R}{$ENDIF}

constructor TRALJSONObject.Create;
begin
  inherited Create;
  FValues := TObjectList.Create(True);
end;

destructor TRALJSONObject.Destroy;
begin
  FreeJSONValues(FValues);
  inherited;
end;

function TRALJSONObject.Add(const Name: StringRAL; Value: TRALJSON): TRALJSONObject;
begin
  if Value = nil then
  begin
    Result := Add(Name);
    Exit;
  end;
  if Value = Self then
    raise ERALException.Create(ecJSONInvalidChild);
  if IndexOf(Name) >= 0 then
    raise ERALException.CreateFmt(ecJSONDuplicateMember, [Name]);
  AddParsed(Name, Value);
  Result := Self;
end;

procedure TRALJSONObject.AddParsed(
  const Name: StringRAL;
  Value: TRALJSON
);
var
  Count: Integer;
begin
  { Private parser insertion: CompleteToken already checked this key. Room is
    made first, so a failing add leaves the object as it was }
  Count := FValues.Count;
  if Count = Length(FNames) then
    SetLength(FNames, Count * 2 + 4);
  if (Count >= cJSONIndexAbove) and ((FIndex = nil) or ((Count + 1) * 2 > Length(FIndex))) then
    Reindex(Count + 1);
  FValues.Add(Value);
  FNames[Count] := Name;
  if FIndex <> nil then
    IndexMember(Count);
end;

function TRALJSONObject.IndexOf(const Name: StringRAL): Integer;
var
  I: Integer;
  Mask: Integer;
  Slot: Integer;
begin
  { only reads: a tree several threads read at once is never changed by them }
  if FIndex = nil then
  begin
    for I := 0 to FValues.Count - 1 do
      if FNames[I] = Name then
      begin
        Result := I;
        Exit;
      end;
    Result := -1;
    Exit;
  end;
  Mask := Length(FIndex) - 1;
  Slot := Integer(NameHash(Name) and Cardinal(Mask));
  while FIndex[Slot] <> 0 do
  begin
    Result := FIndex[Slot] - 1;
    if FNames[Result] = Name then
      Exit;
    Slot := (Slot + 1) and Mask;
  end;
  Result := -1;
end;

procedure TRALJSONObject.IndexMember(Index: Integer);
var
  Mask: Integer;
  Slot: Integer;
begin
  { linear probing: a run ends at an empty slot }
  Mask := Length(FIndex) - 1;
  Slot := Integer(NameHash(FNames[Index]) and Cardinal(Mask));
  while FIndex[Slot] <> 0 do
    Slot := (Slot + 1) and Mask;
  FIndex[Slot] := Index + 1;
end;

procedure TRALJSONObject.Reindex(Capacity: Integer);
var
  I: Integer;
  Size: Integer;
begin
  FIndex := nil;
  if Capacity <= cJSONIndexAbove then
    Exit;
  { a power of two at least four times the members: rebuilt when half full }
  Size := 32;
  while (Size < Capacity * 4) and (Size < MaxInt div 2) do
    Size := Size * 2;
  SetLength(FIndex, Size);
  FillChar(FIndex[0], Size * SizeOf(Integer), 0);
  for I := 0 to FValues.Count - 1 do
    IndexMember(I);
end;

function TRALJSONObject.GetKind: TRALJSONKind;
begin
  Result := rjkObject;
end;

function TRALJSONObject.GetCount: Integer;
begin
  if Self = nil then
    Result := 0
  else
    Result := FValues.Count;
end;

function TRALJSONObject.GetName(Index: Integer): StringRAL;
begin
  if Self = nil then
    Result := ''
  else
  begin
    if (Index < 0) or (Index >= FValues.Count) then
      raise EListError.CreateFmt(SListIndexError, [Index]);
    Result := FNames[Index];
  end;
end;

function TRALJSONObject.GetItem(Index: Integer): TRALJSON;
begin
  Result := TRALJSON(FValues[Index]);
end;

function TRALJSONObject.Extract(const Name: StringRAL): TRALJSON;
var
  I: Integer;
  Last: Integer;
begin
  Result := nil;
  I := IndexOf(Name);
  if I < 0 then
    Exit;
  Result := TRALJSON(FValues.Extract(FValues[I]));
  Last := FValues.Count;
  while I < Last do
  begin
    FNames[I] := FNames[I + 1];
    Inc(I);
  end;
  FNames[Last] := '';
  { the positions after it moved: the index is built again (or dropped) }
  if FIndex <> nil then
    Reindex(Last);
end;

function TRALJSONObject.Find(const Name: StringRAL): TRALJSON;
var
  I: Integer;
begin
  I := IndexOf(Name);
  if I < 0 then
    Result := nil
  else
    Result := TRALJSON(FValues[I]);
end;

function TRALJSONObject.GetValue(const Name: StringRAL): TRALJSON;
begin
  Result := Find(Name);
  if Result = nil then
    raise ERALException.CreateFmt(ecJSONMemberNotFound, [Name]);
end;

function TRALJSONObject.ToJSON: StringRAL;
var
  Buffer: TRALJSONTextBuffer;
begin
  Buffer.Count := 0;
  AppendJSON(Self, Buffer);
  Result := Buffer.Finish;
end;

constructor TRALJSONArray.Create;
begin
  inherited Create;
  FValues := TObjectList.Create(True);
end;

destructor TRALJSONArray.Destroy;
begin
  FreeJSONValues(FValues);
  inherited;
end;

function TRALJSONArray.Add(Value: TRALJSON): TRALJSONArray;
begin
  if Value = nil then
  begin
    Result := Add;
    Exit;
  end;
  if Value = Self then
    raise ERALException.Create(ecJSONInvalidChild);
  FValues.Add(Value);
  Result := Self;
end;

procedure TRALJSONArray.Delete(Index: Integer);
begin
  // the list owns its values: Delete frees the one at Index
  FValues.Delete(Index);
end;

function TRALJSONArray.GetKind: TRALJSONKind;
begin
  Result := rjkArray;
end;

procedure TRALJSONArray.Insert(Index: Integer; Value: TRALJSON);
var
  vNull: TRALJSON;
begin
  if Value = Self then
    raise ERALException.Create(ecJSONInvalidChild);
  if Value <> nil then
  begin
    // an index out of range raises and leaves Value to the caller
    FValues.Insert(Index, Value);
    Exit;
  end;
  vNull := TRALJSONNull.Create;
  try
    FValues.Insert(Index, vNull);
  except
    vNull.Free;
    raise;
  end;
end;

function TRALJSONArray.GetCount: Integer;
begin
  if Self = nil then
    Result := 0
  else
    Result := FValues.Count;
end;

function TRALJSONArray.GetItem(Index: Integer): TRALJSON;
begin
  Result := TRALJSON(FValues[Index]);
end;

function TRALJSONArray.ToJSON: StringRAL;
var
  Buffer: TRALJSONTextBuffer;
begin
  Buffer.Count := 0;
  AppendJSON(Self, Buffer);
  Result := Buffer.Finish;
end;

constructor TRALJSONString.Create(const Value: StringRAL);
begin
  inherited Create;
  FValue := Value;
end;

function TRALJSONString.GetKind: TRALJSONKind;
begin
  Result := rjkString;
end;

function TRALJSONString.GetAsString: StringRAL;
begin
  Result := FValue;
end;

function TRALJSONString.ToJSON: StringRAL;
begin
  Result := QuoteText(FValue);
end;

constructor TRALJSONNumber.Create(const Value: StringRAL);
begin
  inherited Create;
  ValidateJSONNumber(Value);
  FValue := Value;
end;

function TRALJSONNumber.GetKind: TRALJSONKind;
begin
  Result := rjkNumber;
end;

function TRALJSONNumber.GetAsNumber: Double;
var
  Settings: TFormatSettings;
begin
  {$IFDEF FPC}
  Settings := DefaultFormatSettings;
  {$ELSE}
  Settings := TFormatSettings.Create;
  {$ENDIF}
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  if not TryStrToFloat(FValue, Result, Settings) then
    raise ERALException.Create(ecJSONNumberDoubleRange);
  if IsNan(Result) or IsInfinite(Result) then
    raise ERALException.Create(ecJSONNumberDoubleRange);
end;

function TRALJSONNumber.GetAsInt64: Int64;
begin
  if not TryStrToInt64(FValue, Result) then
    raise ERALException.Create(ecJSONNumberNotInt64);
end;

function TRALJSONNumber.ToJSON: StringRAL;
begin
  Result := FValue;
end;

constructor TRALJSONBoolean.Create(Value: Boolean);
begin
  inherited Create;
  FValue := Value;
end;

function TRALJSONBoolean.GetKind: TRALJSONKind;
begin
  Result := rjkBoolean;
end;

function TRALJSONBoolean.GetAsBoolean: Boolean;
begin
  Result := FValue;
end;

function TRALJSONBoolean.ToJSON: StringRAL;
begin
  if FValue then
    Result := 'true'
  else
    Result := 'false';
end;

function TRALJSONNull.GetKind: TRALJSONKind;
begin
  Result := rjkNull;
end;

function TRALJSONNull.ToJSON: StringRAL;
begin
  Result := 'null';
end;

constructor TRALJSONTokenReader.Create(const Text: UnicodeString);
begin
  inherited Create;
  FText := Text;
  FPosition := 1;
end;

function TRALJSONTokenReader.Peek: WideChar;
begin
  if FPosition > Length(FText) then
    Result := #0
  else
    Result := FText[FPosition];
end;

procedure TRALJSONTokenReader.Fail(AErrorCode: Integer; const Detail: string);
begin
  if Detail <> '' then
    raise ERALException.CreateFmt(AErrorCode, emJSONErrorPosition, [Detail, FPosition]);
  raise ERALException.CreateFmt(AErrorCode, emJSONErrorPosition,
    [RALGetErrorMessage(AErrorCode), FPosition]);
end;

procedure TRALJSONTokenReader.Expect(Value: WideChar);
begin
  if Peek <> Value then
    Fail(ecJSONUnexpectedCharacter);
  Inc(FPosition);
end;

function TRALJSONTokenReader.ReadHex: Word;
var
  I: Integer;
  Digit: Integer;
  C: WideChar;
begin
  Result := 0;
  for I := 1 to 4 do
  begin
    C := Peek;
    if (C >= '0') and (C <= '9') then
      Digit := Ord(C) - Ord('0')
    else if (C >= 'A') and (C <= 'F') then
      Digit := Ord(C) - Ord('A') + 10
    else if (C >= 'a') and (C <= 'f') then
      Digit := Ord(C) - Ord('a') + 10
    else
    begin
      Fail(ecJSONInvalidUnicodeEscape);
      Digit := 0;
    end;
    Result := (Result shl 4) or Digit;
    Inc(FPosition);
  end;
end;

function TRALJSONTokenReader.ReadString: StringRAL;
var
  Text: UnicodeString;
  C: WideChar;
  HighSurrogate: Word;
  LowSurrogate: Word;
  Written: Integer;

  procedure AppendChar(Value: WideChar);
  begin
    Inc(Written);
    Text[Written] := Value;
  end;

begin
  Expect('"');
  SetLength(Text, Length(FText));
  Written := 0;
  while Peek <> '"' do
  begin
    if (FPosition > Length(FText)) or (Ord(Peek) < 32) then
      Fail(ecJSONUnterminatedString);
    C := Peek;
    Inc(FPosition);
    if C = '\' then
    begin
      C := Peek;
      Inc(FPosition);
      case C of
        '"', '\', '/':
          AppendChar(C);
        'b':
          AppendChar(#8);
        'f':
          AppendChar(#12);
        'n':
          AppendChar(#10);
        'r':
          AppendChar(#13);
        't':
          AppendChar(#9);
        'u':
          begin
            HighSurrogate := ReadHex;
            if (HighSurrogate >= $D800) and (HighSurrogate <= $DBFF) then
            begin
              Expect('\');
              Expect('u');
              LowSurrogate := ReadHex;
              if (LowSurrogate < $DC00) or (LowSurrogate > $DFFF) then
                Fail(ecJSONUnpairedUnicodeSurrogate);
              AppendChar(WideChar(HighSurrogate));
              AppendChar(WideChar(LowSurrogate));
            end
            else if (HighSurrogate >= $DC00) and (HighSurrogate <= $DFFF) then
              Fail(ecJSONUnpairedUnicodeSurrogate)
            else
              AppendChar(WideChar(HighSurrogate));
          end;
      else
        Fail(ecJSONInvalidEscape);
      end;
    end
    else if (Ord(C) >= $D800) and (Ord(C) <= $DBFF) then
    begin
      if (Ord(Peek) < $DC00) or (Ord(Peek) > $DFFF) then
        Fail(ecJSONUnpairedUnicodeSurrogate);
      AppendChar(C);
      AppendChar(Peek);
      Inc(FPosition);
    end
    else if (Ord(C) >= $DC00) and (Ord(C) <= $DFFF) then
      Fail(ecJSONUnpairedUnicodeSurrogate)
    else
      AppendChar(C);
  end;
  Inc(FPosition);
  SetLength(Text, Written);
  Result := NativeText(Text);
end;

constructor TRALJSONParser.Create(
  MaxDocumentSize: Int64;
  MaxTokenSize: Integer;
  MaxDepth: Integer
);
begin
  inherited Create;
  SetMaxDocumentSize(MaxDocumentSize);
  SetMaxTokenSize(MaxTokenSize);
  SetMaxDepth(MaxDepth);
  Reset;
end;

procedure TRALJSONParser.CheckLimitChange;
begin
  if (FTotalBytes <> 0) or FFinished or FFailed then
    raise ERALException.Create(ecJSONResetBeforeLimits);
end;

procedure TRALJSONParser.SetMaxDocumentSize(Value: Int64);
begin
  CheckLimitChange;
  if Value < 0 then
    raise ERALException.Create(ecJSONNegativeMaxDocumentSize);
  FMaxDocumentSize := Value;
end;

procedure TRALJSONParser.SetMaxTokenSize(Value: Integer);
begin
  CheckLimitChange;
  if Value < 0 then
    raise ERALException.Create(ecJSONNegativeMaxTokenSize);
  FMaxTokenSize := Value;
end;

procedure TRALJSONParser.SetMaxDepth(Value: Integer);
begin
  CheckLimitChange;
  if Value < 0 then
    raise ERALException.Create(ecJSONNegativeMaxDepth);
  FMaxDepth := Value;
end;

destructor TRALJSONParser.Destroy;
begin
  FRoot.Free;
  inherited;
end;

procedure TRALJSONParser.Reset;
var
  I: Integer;
begin
  FreeAndNil(FRoot);
  for I := 0 to FDepth - 1 do
  begin
    FFrames[I].Container := nil;
    FFrames[I].MemberName := '';
  end;
  FDepth := 0;
  FTokenKind := rjtkNone;
  FToken := '';
  FTokenLength := 0;
  FLiteral := '';
  FEscaped := False;
  FTokenHasEscape := False;
  FTokenIsASCII := True;
  FBOMLength := 0;
  FTotalBytes := 0;
  FFinished := False;
  FFailed := False;
end;

procedure TRALJSONParser.EnsureActive;
begin
  if FFinished then
    raise ERALException.Create(ecJSONParserFinished);
  if FFailed then
    raise ERALException.Create(ecJSONParserFailed);
end;

procedure TRALJSONParser.Fail(AErrorCode: Integer; const Detail: string);
begin
  if Detail <> '' then
    raise ERALException.CreateFmt(AErrorCode, emJSONErrorBytePosition, [Detail, FTotalBytes]);
  raise ERALException.CreateFmt(AErrorCode, emJSONErrorBytePosition,
    [RALGetErrorMessage(AErrorCode), FTotalBytes]);
end;

procedure TRALJSONParser.AppendToken(Value: Byte);
var
  Capacity: Integer;
begin
  if (FMaxTokenSize > 0) and (FTokenLength >= FMaxTokenSize) then
    Fail(ecJSONTokenTooLarge);
  if FTokenLength = MaxInt then
    raise EIntOverflow.Create('JSON token exceeds the string index capacity.');
  if FTokenLength = Length(FToken) then
  begin
    if Length(FToken) > MaxInt div 2 then
      Capacity := MaxInt
    else
      Capacity := Length(FToken) * 2;
    if Capacity < 256 then
      Capacity := 256;
    if (FMaxTokenSize > 0) and (Capacity > FMaxTokenSize) then
      Capacity := FMaxTokenSize;
    SetLength(FToken, Capacity);
  end;
  if Value >= 128 then
    FTokenIsASCII := False;
  if Value = Ord('\') then
    FTokenHasEscape := True;
  Inc(FTokenLength);
  FToken[FTokenLength] := AnsiChar(Value);
end;

procedure TRALJSONParser.AddValue(Value: TRALJSON);
var
  Index: Integer;
begin
  try
    Index := FDepth - 1;
    if Index < 0 then
    begin
      if FRoot <> nil then
        Fail(ecJSONUnexpectedTrailingContent);
      FRoot := Value;
    end
    else
      case FFrames[Index].Expectation of
        rjeObjectValue:
          begin
            TRALJSONObject(FFrames[Index].Container).AddParsed(FFrames[Index].MemberName, Value);
            FFrames[Index].MemberName := '';
            FFrames[Index].Expectation := rjeObjectCommaOrEnd;
          end;
        rjeArrayValueOrEnd, rjeArrayValue:
          begin
            TRALJSONArray(FFrames[Index].Container).FValues.Add(Value);
            FFrames[Index].Expectation := rjeArrayCommaOrEnd;
          end;
      else
        Fail(ecJSONUnexpectedValue);
      end;
  except
    Value.Free;
    raise;
  end;
end;

function TRALJSONParser.TokenText(
  Start: Integer;
  Count: Integer
): StringRAL;
begin
  SetLength(Result, Count);
  if Count > 0 then
    Move(FToken[Start], Result[1], Count);
end;

procedure TRALJSONParser.CompleteToken;
var
  Reader: TRALJSONTokenReader;
  Text: StringRAL;
  Index: Integer;
begin
  case FTokenKind of
    rjtkString:
      begin
        if not FTokenHasEscape then
        begin
          if not FTokenIsASCII then
            ValidateUTF8Range(FToken, 2, FTokenLength - 2);
          Text := TokenText(2, FTokenLength - 2);
        end
        else
        begin
          Reader := TRALJSONTokenReader.Create(DecodeUTF8Range(FToken, 1, FTokenLength));
          try
            Text := Reader.ReadString;
          finally
            Reader.Free;
          end;
        end;
        Index := FDepth - 1;
        if (Index >= 0) and
           (FFrames[Index].Expectation in [rjeObjectKeyOrEnd, rjeObjectKey]) then
        begin
          if TRALJSONObject(FFrames[Index].Container).IndexOf(Text) >= 0 then
            Fail(ecJSONDuplicateMember, Format(emJSONDuplicateMember, [Text]));
          FFrames[Index].MemberName := Text;
          FFrames[Index].Expectation := rjeObjectColon;
        end
        else
          AddValue(TRALJSONString.Create(Text));
      end;
    rjtkNumber:
      AddValue(TRALJSONNumber.Create(TokenText(1, FTokenLength)));
    rjtkLiteral:
      begin
        if FTokenLength <> Length(FLiteral) then
          Fail(ecJSONIncompleteLiteral);
        if FLiteral = 'null' then
          AddValue(TRALJSONNull.Create)
        else
          AddValue(TRALJSONBoolean.Create(FLiteral = 'true'));
      end;
  else
    Fail(ecJSONNoTokenToComplete);
  end;
  FTokenKind := rjtkNone;
  FTokenHasEscape := False;
  FTokenIsASCII := True;
  FTokenLength := 0;
  FLiteral := '';
  if Length(FToken) > 8192 then
    SetLength(FToken, 8192);
end;

procedure TRALJSONParser.StartContainer(IsObject: Boolean);
var
  Container: TRALJSON;
  Capacity: Integer;
begin
  if (FMaxDepth > 0) and (FDepth >= FMaxDepth) then
    Fail(ecJSONDepthExceeded);
  if FDepth >= MaxInt div SizeOf(TRALJSONParserFrame) then
    raise EIntOverflow.Create('JSON nesting exceeds the frame index capacity.');
  if FDepth = Length(FFrames) then
  begin
    if Length(FFrames) > (MaxInt div SizeOf(TRALJSONParserFrame)) div 2 then
      Capacity := MaxInt div SizeOf(TRALJSONParserFrame)
    else
      Capacity := Length(FFrames) * 2;
    if Capacity < 16 then
      Capacity := 16;
    if (FMaxDepth > 0) and (Capacity > FMaxDepth) then
      Capacity := FMaxDepth;
    SetLength(FFrames, Capacity);
  end;
  if IsObject then
    Container := TRALJSONObject.Create
  else
    Container := TRALJSONArray.Create;
  AddValue(Container);
  FFrames[FDepth].Container := Container;
  if IsObject then
    FFrames[FDepth].Expectation := rjeObjectKeyOrEnd
  else
    FFrames[FDepth].Expectation := rjeArrayValueOrEnd;
  Inc(FDepth);
end;

procedure TRALJSONParser.CloseContainer(IsObject: Boolean);
var
  Index: Integer;
begin
  Index := FDepth - 1;
  if Index < 0 then
    Fail(ecJSONUnexpectedClosingDelimiter);
  if IsObject then
  begin
    if not (FFrames[Index].Container is TRALJSONObject) or
       not (FFrames[Index].Expectation in [rjeObjectKeyOrEnd, rjeObjectCommaOrEnd]) then
      Fail(ecJSONIncompleteObject);
  end
  else if not (FFrames[Index].Container is TRALJSONArray) or
          not (FFrames[Index].Expectation in [rjeArrayValueOrEnd, rjeArrayCommaOrEnd]) then
    Fail(ecJSONIncompleteArray);
  FFrames[Index].Container := nil;
  FFrames[Index].MemberName := '';
  Dec(FDepth);
end;

procedure TRALJSONParser.Consume(Value: Byte);
var
  Index: Integer;
begin
  if FBOMLength <> 0 then
  begin
    if ((FBOMLength = 1) and (Value <> $BB)) or
       ((FBOMLength = 2) and (Value <> $BF)) then
      Fail(ecUTF8InvalidBOM);
    Inc(FBOMLength);
    if FBOMLength = 3 then
      FBOMLength := 0;
    Exit;
  end;
  if (FTotalBytes = 1) and (Value = $EF) then
  begin
    FBOMLength := 1;
    Exit;
  end;
  case FTokenKind of
    rjtkString:
      begin
        if Value < 32 then
          Fail(ecJSONUnescapedControlCharacter);
        AppendToken(Value);
        if FEscaped then
          FEscaped := False
        else if Value = Ord('\') then
          FEscaped := True
        else if Value = Ord('"') then
          CompleteToken;
        Exit;
      end;
    rjtkNumber:
      begin
        if ((Value >= Ord('0')) and (Value <= Ord('9'))) or
           (Value = Ord('-')) or (Value = Ord('+')) or (Value = Ord('.')) or
           (Value = Ord('e')) or (Value = Ord('E')) then
        begin
          AppendToken(Value);
          Exit;
        end;
        CompleteToken;
        { The delimiter still belongs to the surrounding object/array. }
      end;
    rjtkLiteral:
      begin
        if Value <> Ord(FLiteral[FTokenLength + 1]) then
          Fail(ecJSONInvalidLiteral);
        AppendToken(Value);
        if FTokenLength = Length(FLiteral) then
          CompleteToken;
        Exit;
      end;
  end;
  Index := FDepth - 1;
  case Value of
    9, 10, 13, 32:
      Exit;
    Ord('{'):
      StartContainer(True);
    Ord('['):
      StartContainer(False);
    Ord('}'):
      CloseContainer(True);
    Ord(']'):
      CloseContainer(False);
    Ord(':'):
      begin
        if Index < 0 then
          Fail(ecJSONUnexpectedColon);
        if FFrames[Index].Expectation <> rjeObjectColon then
          Fail(ecJSONUnexpectedColon);
        FFrames[Index].Expectation := rjeObjectValue;
      end;
    Ord(','):
      begin
        if Index < 0 then
          Fail(ecJSONUnexpectedComma);
        case FFrames[Index].Expectation of
          rjeObjectCommaOrEnd:
            FFrames[Index].Expectation := rjeObjectKey;
          rjeArrayCommaOrEnd:
            FFrames[Index].Expectation := rjeArrayValue;
        else
          Fail(ecJSONUnexpectedComma);
        end;
      end;
    Ord('"'):
      begin
        FTokenKind := rjtkString;
        FEscaped := False;
        AppendToken(Value);
      end;
    Ord('-'), Ord('0')..Ord('9'):
      begin
        FTokenKind := rjtkNumber;
        AppendToken(Value);
      end;
    Ord('t'), Ord('f'), Ord('n'):
      begin
        FTokenKind := rjtkLiteral;
        if Value = Ord('t') then
          FLiteral := 'true'
        else if Value = Ord('f') then
          FLiteral := 'false'
        else
          FLiteral := 'null';
        AppendToken(Value);
      end;
  else
    Fail(ecJSONUnexpectedCharacter);
  end;
end;

procedure TRALJSONParser.Update(
  const Buffer;
  Count: NativeInt
);
var
  Cursor: PByte;
  I: NativeInt;
begin
  EnsureActive;
  try
    if Count < 0 then
      Fail(ecJSONNegativeBlockSize);
    if Count > High(Int64) - FTotalBytes then
      raise EIntOverflow.Create('JSON byte count exceeds Int64 capacity.');
    if (FMaxDocumentSize > 0) and (Count > FMaxDocumentSize - FTotalBytes) then
      Fail(ecJSONInputTooLarge);
    Cursor := @Buffer;
    for I := 0 to Count - 1 do
    begin
      Inc(FTotalBytes);
      Consume(Cursor^);
      Inc(Cursor);
    end;
  except
    FFailed := True;
    raise;
  end;
end;

procedure TRALJSONParser.Update(const Bytes: RawByteString);
begin
  if Length(Bytes) = 0 then
    Update(Bytes, 0)
  else
    Update(Bytes[1], Length(Bytes));
end;

function TRALJSONParser.Finish: TRALJSON;
begin
  EnsureActive;
  try
    if FBOMLength <> 0 then
      Fail(ecUTF8IncompleteBOM);
    if FTokenKind = rjtkNumber then
      CompleteToken
    else if FTokenKind <> rjtkNone then
      Fail(ecJSONIncompleteToken);
    if FDepth <> 0 then
      Fail(ecJSONIncompleteContainer);
    if FRoot = nil then
      Fail(ecJSONValueExpected);
    Result := FRoot;
    FRoot := nil;
    FFinished := True;
    FToken := '';
  except
    FFailed := True;
    raise;
  end;
end;

end.
