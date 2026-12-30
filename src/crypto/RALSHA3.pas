/// SHA-3 (FIPS 202), SHAKE, cSHAKE and KMAC (NIST SP 800-185) over Keccak-f[1600]
unit RALSHA3;

interface

uses
  Classes, SysUtils,
  RALHashBase, RALTypes;

type
  /// The SHA-3 variants.
  TRALSHA3Versions = (rs3_224, rs3_256, rs3_384, rs3_512);

  /// SHA-3-224, SHA-3-256, SHA-3-384 and SHA-3-512 (FIPS 202).
  TRALSHA3 = class(TRALHashBase)
  private
    /// The block (the sponge rate) being filled.
    FBuffer: array[0..143] of byte;
    /// Size of the digest, in bytes.
    FHashSize: IntegerRAL;
    /// The Keccak state, 25 lanes.
    FState: array[0..24] of UInt64RAL;
    FVersion: TRALSHA3Versions;
    FRate: IntegerRAL;
  protected
    procedure Compress; override;
    function Finalize: TBytes; override;
    function GetBuffer(AIndex: IntegerRAL): Pointer; override;
    function GetBufLength: IntegerRAL; override;
    procedure Initialize; override;
    procedure SetVersion(const Value: TRALSHA3Versions);
  public
    constructor Create;
    destructor Destroy; override;
  published
    /// Which variant the hash computes.
    property Version: TRALSHA3Versions read FVersion write SetVersion;
  end;

  /// SHAKE128 and SHAKE256 as an extendable-output function that can be read in pieces.
  TRALSHAKE = class
  private
    FBuffer: array[0..167] of byte;
    FPos: IntegerRAL;
    FRate: IntegerRAL;
    FSqueezing: boolean;
    FState: array[0..24] of UInt64RAL;
    FSuffix: byte;
    procedure Permute;
    procedure Start(ASecurity: IntegerRAL; ASuffix: byte);
  public
    /// SHAKE128 (ABits = 128) or SHAKE256 (ABits = 256).
    constructor Create(ABits: IntegerRAL);
    /// cSHAKE (SP 800-185) with a function name and a customization string.
    constructor CreateCustom(ABits: IntegerRAL; const AName, ACustom: TBytes);
    destructor Destroy; override;
    /// Feeds ALength bytes; only before the first Squeeze.
    procedure Absorb(AData: Pointer; ALength: IntegerRAL); overload;
    procedure Absorb(const AData: TBytes); overload;
    /// Pads and starts the output; called by the first Squeeze when forgotten.
    procedure Finish;
    /// Writes ALength output bytes at AOut; call as many times as needed.
    procedure Squeeze(AOut: Pointer; ALength: IntegerRAL); overload;
    function Squeeze(ALength: IntegerRAL): TBytes; overload;
    /// Back to the state after Create.
    procedure Reset;
  end;

/// One-shot SHA-3 digests.
function RALSHA3_224(const AData: TBytes): TBytes;
function RALSHA3_256(const AData: TBytes): TBytes;
function RALSHA3_384(const AData: TBytes): TBytes;
function RALSHA3_512(const AData: TBytes): TBytes;
/// One-shot SHAKE128 / SHAKE256 with AOutLen bytes of output.
function RALSHAKE128(const AData: TBytes; AOutLen: IntegerRAL): TBytes;
function RALSHAKE256(const AData: TBytes; AOutLen: IntegerRAL): TBytes;
/// KMAC128 / KMAC256 (SP 800-185) with AOutLen bytes of output.
function RALKMAC128(const AKey, AData, ACustom: TBytes; AOutLen: IntegerRAL): TBytes;
function RALKMAC256(const AKey, AData, ACustom: TBytes; AOutLen: IntegerRAL): TBytes;

implementation

{$Q-}
{$R-}
{ FPC reads a hex literal past High(Int64) as negative and warns, though the
  value it stores is right }
{$IFDEF FPC}{$WARN 4110 OFF}{$ENDIF}

const
  KeccakRC: array[0..23] of UInt64RAL = (
    $0000000000000001, $0000000000008082, $800000000000808A, $8000000080008000,
    $000000000000808B, $0000000080000001, $8000000080008081, $8000000000008009,
    $000000000000008A, $0000000000000088, $0000000080008009, $000000008000000A,
    $000000008000808B, $800000000000008B, $8000000000008089, $8000000000008003,
    $8000000000008002, $8000000000000080, $000000000000800A, $800000008000000A,
    $8000000080008081, $8000000000008080, $0000000080000001, $8000000080008008);

  KeccakRot: array[0..23] of byte = (
    1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 2, 14, 27, 41, 56, 8, 25, 43, 62, 18,
    39, 61, 20, 44);

  KeccakPi: array[0..23] of byte = (
    10, 7, 11, 17, 18, 3, 5, 16, 8, 21, 24, 4, 15, 23, 19, 13, 12, 2, 20, 14,
    22, 9, 6, 1);

function Rotl(AValue: UInt64RAL; ACount: IntegerRAL): UInt64RAL; inline;
begin
  Result := (AValue shl ACount) or (AValue shr (64 - ACount));
end;

{ Keccak-f[1600]. Every index is a constant of the round, never data. }
procedure KeccakF1600(var S: array of UInt64RAL);
var
  vBC: array[0..4] of UInt64RAL;
  vT, vTmp: UInt64RAL;
  vRound, I, J: IntegerRAL;
begin
  for vRound := 0 to 23 do
  begin
    for I := 0 to 4 do
      vBC[I] := S[I] xor S[I + 5] xor S[I + 10] xor S[I + 15] xor S[I + 20];
    for I := 0 to 4 do
    begin
      vT := vBC[(I + 4) mod 5] xor Rotl(vBC[(I + 1) mod 5], 1);
      J := 0;
      while J < 25 do
      begin
        S[J + I] := S[J + I] xor vT;
        Inc(J, 5);
      end;
    end;

    vT := S[1];
    for I := 0 to 23 do
    begin
      J := KeccakPi[I];
      vTmp := S[J];
      S[J] := Rotl(vT, KeccakRot[I]);
      vT := vTmp;
    end;

    J := 0;
    while J < 25 do
    begin
      for I := 0 to 4 do
        vBC[I] := S[J + I];
      for I := 0 to 4 do
        S[J + I] := S[J + I] xor ((not vBC[(I + 1) mod 5]) and vBC[(I + 2) mod 5]);
      Inc(J, 5);
    end;

    S[0] := S[0] xor KeccakRC[vRound];
  end;
end;

{ XORs ALen bytes into the state, little endian lane by lane, from AOffset }
procedure XorBytes(var S: array of UInt64RAL; AOffset: IntegerRAL; AData: PByte;
  ALen: IntegerRAL);
var
  I, P: IntegerRAL;
begin
  for I := 0 to ALen - 1 do
  begin
    P := AOffset + I;
    S[P shr 3] := S[P shr 3] xor (UInt64RAL(AData[I]) shl ((P and 7) * 8));
  end;
end;

procedure ExtractBytes(const S: array of UInt64RAL; AOffset: IntegerRAL;
  AOut: PByte; ALen: IntegerRAL);
var
  I, P: IntegerRAL;
begin
  for I := 0 to ALen - 1 do
  begin
    P := AOffset + I;
    AOut[I] := Byte(S[P shr 3] shr ((P and 7) * 8));
  end;
end;

{ TRALSHA3 }

procedure TRALSHA3.Compress;
begin
  XorBytes(FState, 0, @FBuffer[0], FRate);
  KeccakF1600(FState);
  inherited;
end;

constructor TRALSHA3.Create;
begin
  inherited Create;
  SetVersion(rs3_256);
end;

destructor TRALSHA3.Destroy;
begin
  FillChar(FState, SizeOf(FState), 0);
  FillChar(FBuffer, SizeOf(FBuffer), 0);
  inherited;
end;

function TRALSHA3.Finalize: TBytes;
var
  vIndex: IntegerRAL;
begin
  Result := nil;
  vIndex := GetIndex;
  FillChar(FBuffer[vIndex], FRate - vIndex, 0);
  FBuffer[vIndex] := FBuffer[vIndex] xor $06;
  FBuffer[FRate - 1] := FBuffer[FRate - 1] xor $80;
  Compress;

  SetLength(Result, FHashSize);
  ExtractBytes(FState, 0, @Result[0], FHashSize);

  inherited Finalize;
end;

function TRALSHA3.GetBuffer(AIndex: IntegerRAL): Pointer;
begin
  Result := Pointer(@FBuffer[AIndex]);
end;

function TRALSHA3.GetBufLength: IntegerRAL;
begin
  Result := FRate;
end;

procedure TRALSHA3.Initialize;
begin
  FillChar(FState, SizeOf(FState), 0);
  FillChar(FBuffer, SizeOf(FBuffer), 0);
  inherited;
end;

procedure TRALSHA3.SetVersion(const Value: TRALSHA3Versions);
begin
  FVersion := Value;
  case Value of
    rs3_224: FHashSize := 28;
    rs3_256: FHashSize := 32;
    rs3_384: FHashSize := 48;
    rs3_512: FHashSize := 64;
  end;
  FRate := 200 - 2 * FHashSize;
  Initialize;
end;

{ TRALSHAKE }

procedure TRALSHAKE.Absorb(AData: Pointer; ALength: IntegerRAL);
var
  vTake: IntegerRAL;
  vPtr: PByte;
begin
  if FSqueezing then
    raise Exception.Create('SHAKE: Absorb after Squeeze');
  vPtr := PByte(AData);
  while ALength > 0 do
  begin
    vTake := FRate - FPos;
    if vTake > ALength then
      vTake := ALength;
    Move(vPtr^, FBuffer[FPos], vTake);
    Inc(FPos, vTake);
    Inc(vPtr, vTake);
    Dec(ALength, vTake);
    if FPos = FRate then
      Permute;
  end;
end;

procedure TRALSHAKE.Absorb(const AData: TBytes);
begin
  if Length(AData) > 0 then
    Absorb(@AData[0], Length(AData));
end;

constructor TRALSHAKE.Create(ABits: IntegerRAL);
begin
  inherited Create;
  Start(ABits, $1F);
end;

{ left_encode / right_encode / encode_string / bytepad of SP 800-185 }
function LeftEncode(AValue: UInt64RAL): TBytes;
var
  vN: IntegerRAL;
  vTmp: UInt64RAL;
  I: IntegerRAL;
begin
  Result := nil;
  vN := 1;
  vTmp := AValue shr 8;
  while vTmp <> 0 do
  begin
    Inc(vN);
    vTmp := vTmp shr 8;
  end;
  SetLength(Result, vN + 1);
  Result[0] := vN;
  for I := 1 to vN do
    Result[I] := Byte(AValue shr (8 * (vN - I)));
end;

function RightEncode(AValue: UInt64RAL): TBytes;
var
  vN, I: IntegerRAL;
  vTmp: UInt64RAL;
begin
  Result := nil;
  vN := 1;
  vTmp := AValue shr 8;
  while vTmp <> 0 do
  begin
    Inc(vN);
    vTmp := vTmp shr 8;
  end;
  SetLength(Result, vN + 1);
  for I := 1 to vN do
    Result[I - 1] := Byte(AValue shr (8 * (vN - I)));
  Result[vN] := vN;
end;

function Cat(const A, B: TBytes): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(A) + Length(B));
  if Length(A) > 0 then
    Move(A[0], Result[0], Length(A));
  if Length(B) > 0 then
    Move(B[0], Result[Length(A)], Length(B));
end;

function EncodeString(const S: TBytes): TBytes;
begin
  Result := Cat(LeftEncode(UInt64RAL(Length(S)) * 8), S);
end;

function BytePad(const X: TBytes; AW: IntegerRAL): TBytes;
var
  vLen: IntegerRAL;
begin
  Result := Cat(LeftEncode(AW), X);
  vLen := Length(Result);
  SetLength(Result, ((vLen + AW - 1) div AW) * AW);
  if Length(Result) > vLen then
    FillChar(Result[vLen], Length(Result) - vLen, 0);
end;

constructor TRALSHAKE.CreateCustom(ABits: IntegerRAL; const AName, ACustom: TBytes);
begin
  inherited Create;
  if (Length(AName) = 0) and (Length(ACustom) = 0) then
    Start(ABits, $1F)
  else
  begin
    Start(ABits, $04);
    Absorb(BytePad(Cat(EncodeString(AName), EncodeString(ACustom)), FRate));
  end;
end;

destructor TRALSHAKE.Destroy;
begin
  FillChar(FState, SizeOf(FState), 0);
  FillChar(FBuffer, SizeOf(FBuffer), 0);
  inherited;
end;

procedure TRALSHAKE.Finish;
begin
  if FSqueezing then
    Exit;
  FillChar(FBuffer[FPos], FRate - FPos, 0);
  FBuffer[FPos] := FBuffer[FPos] xor FSuffix;
  FBuffer[FRate - 1] := FBuffer[FRate - 1] xor $80;
  Permute;
  FSqueezing := True;
  // FPos is the read position in the state while squeezing
  FPos := 0;
end;

procedure TRALSHAKE.Permute;
begin
  if not FSqueezing then
  begin
    XorBytes(FState, 0, @FBuffer[0], FRate);
    FPos := 0;
  end;
  KeccakF1600(FState);
end;

procedure TRALSHAKE.Reset;
begin
  FillChar(FState, SizeOf(FState), 0);
  FillChar(FBuffer, SizeOf(FBuffer), 0);
  FPos := 0;
  FSqueezing := False;
end;

procedure TRALSHAKE.Squeeze(AOut: Pointer; ALength: IntegerRAL);
var
  vTake: IntegerRAL;
  vPtr: PByte;
begin
  Finish;
  vPtr := PByte(AOut);
  while ALength > 0 do
  begin
    if FPos = FRate then
    begin
      KeccakF1600(FState);
      FPos := 0;
    end;
    vTake := FRate - FPos;
    if vTake > ALength then
      vTake := ALength;
    ExtractBytes(FState, FPos, vPtr, vTake);
    Inc(FPos, vTake);
    Inc(vPtr, vTake);
    Dec(ALength, vTake);
  end;
end;

function TRALSHAKE.Squeeze(ALength: IntegerRAL): TBytes;
begin
  Result := nil;
  SetLength(Result, ALength);
  if ALength > 0 then
    Squeeze(@Result[0], ALength);
end;

procedure TRALSHAKE.Start(ASecurity: IntegerRAL; ASuffix: byte);
begin
  if ASecurity = 128 then
    FRate := 168
  else if ASecurity = 256 then
    FRate := 136
  else
    raise Exception.Create('SHAKE: security must be 128 or 256');
  FSuffix := ASuffix;
  Reset;
end;

{ one-shots }

function DoSHA3(AVersion: TRALSHA3Versions; const AData: TBytes): TBytes;
var
  vHash: TRALSHA3;
begin
  vHash := TRALSHA3.Create;
  try
    vHash.Version := AVersion;
    vHash.HashBegin;
    if Length(AData) > 0 then
      vHash.HashUpdate(@AData[0], Length(AData));
    Result := vHash.HashEnd;
  finally
    vHash.Free;
  end;
end;

function RALSHA3_224(const AData: TBytes): TBytes;
begin
  Result := DoSHA3(rs3_224, AData);
end;

function RALSHA3_256(const AData: TBytes): TBytes;
begin
  Result := DoSHA3(rs3_256, AData);
end;

function RALSHA3_384(const AData: TBytes): TBytes;
begin
  Result := DoSHA3(rs3_384, AData);
end;

function RALSHA3_512(const AData: TBytes): TBytes;
begin
  Result := DoSHA3(rs3_512, AData);
end;

function DoSHAKE(ABits: IntegerRAL; const AData: TBytes; AOutLen: IntegerRAL): TBytes;
var
  vX: TRALSHAKE;
begin
  vX := TRALSHAKE.Create(ABits);
  try
    vX.Absorb(AData);
    Result := vX.Squeeze(AOutLen);
  finally
    vX.Free;
  end;
end;

function RALSHAKE128(const AData: TBytes; AOutLen: IntegerRAL): TBytes;
begin
  Result := DoSHAKE(128, AData, AOutLen);
end;

function RALSHAKE256(const AData: TBytes; AOutLen: IntegerRAL): TBytes;
begin
  Result := DoSHAKE(256, AData, AOutLen);
end;

function DoKMAC(ABits: IntegerRAL; const AKey, AData, ACustom: TBytes;
  AOutLen: IntegerRAL): TBytes;
var
  vX: TRALSHAKE;
  vName: TBytes;
begin
  SetLength(vName, 4);
  vName[0] := Ord('K');
  vName[1] := Ord('M');
  vName[2] := Ord('A');
  vName[3] := Ord('C');
  vX := TRALSHAKE.CreateCustom(ABits, vName, ACustom);
  try
    // the rate is 168 for 128 and 136 for 256
    if ABits = 128 then
      vX.Absorb(BytePad(EncodeString(AKey), 168))
    else
      vX.Absorb(BytePad(EncodeString(AKey), 136));
    vX.Absorb(AData);
    vX.Absorb(RightEncode(UInt64RAL(AOutLen) * 8));
    Result := vX.Squeeze(AOutLen);
  finally
    vX.Free;
  end;
end;

function RALKMAC128(const AKey, AData, ACustom: TBytes; AOutLen: IntegerRAL): TBytes;
begin
  Result := DoKMAC(128, AKey, AData, ACustom, AOutLen);
end;

function RALKMAC256(const AKey, AData, ACustom: TBytes; AOutLen: IntegerRAL): TBytes;
begin
  Result := DoKMAC(256, AKey, AData, ACustom, AOutLen);
end;

end.
