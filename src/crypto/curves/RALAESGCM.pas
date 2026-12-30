{ AES-GCM (NIST SP 800-38D) authenticated encryption with 128, 192 and 256-bit
  keys. The blocks go through RALAESCore (AES-NI, or a constant-time Pascal
  AES), GHASH multiplies bit by bit with masks: no table and no branch on
  secret data }
unit RALAESGCM;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{ GHASH and the counter wrap around: no overflow checks }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALAESCore;

{ Encrypts APlain under AKey (16, 24 or 32 bytes) and AIV (12 bytes recommended,
  any non-empty length works), authenticating AAAD too. Returns the ciphertext
  followed by the 16-byte tag. }
function RALAESGCMEncrypt(const AKey, AIV, AAAD, APlain: TBytes): TBytes;
{ Decrypts ACipherTag (ciphertext followed by the 16-byte tag). The tag is
  compared in constant time; when it does not match, returns False and APlain
  is empty. }
function RALAESGCMDecrypt(const AKey, AIV, AAAD, ACipherTag: TBytes;
  out APlain: TBytes): boolean;

implementation

type
  /// One AES block.
  TRALAESBlock = array[0..15] of Byte;
  /// A 128-bit value as two big-endian halves.
  TRALGCMWord = record
    /// First (most significant) 8 bytes.
    Hi: UInt64RAL;
    /// Last 8 bytes.
    Lo: UInt64RAL;
  end;

/// Reads a 16-byte block as four big-endian words.
function LoadWord(const ABlock: TRALAESBlock): TRALGCMWord;
var
  vInt: IntegerRAL;
begin
  Result.Hi := 0;
  Result.Lo := 0;
  for vInt := 0 to 7 do
  begin
    Result.Hi := (Result.Hi shl 8) or ABlock[vInt];
    Result.Lo := (Result.Lo shl 8) or ABlock[8 + vInt];
  end;
end;

/// Writes four big-endian words into a 16-byte block.
procedure StoreWord(const AWord: TRALGCMWord; var ABlock: TRALAESBlock);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to 7 do
  begin
    ABlock[vInt] := Byte(AWord.Hi shr (56 - 8 * vInt));
    ABlock[8 + vInt] := Byte(AWord.Lo shr (56 - 8 * vInt));
  end;
end;

/// Multiplies AY xor AX by H in GF(2^128), bit by bit, using masks.
procedure GHashStep(var AY: TRALGCMWord; const AX, AH: TRALGCMWord);
var
  vZ, vV: TRALGCMWord;
  vInt: IntegerRAL;
  vMask, vBit: UInt64RAL;
  vXor: TRALGCMWord;
begin
  vXor.Hi := AY.Hi xor AX.Hi;
  vXor.Lo := AY.Lo xor AX.Lo;
  vZ.Hi := 0;
  vZ.Lo := 0;
  vV := AH;
  for vInt := 0 to 127 do
  begin
    if vInt < 64 then
      vBit := (vXor.Hi shr (63 - vInt)) and 1
    else
      vBit := (vXor.Lo shr (127 - vInt)) and 1;
    vMask := UInt64RAL(0) - vBit;
    vZ.Hi := vZ.Hi xor (vV.Hi and vMask);
    vZ.Lo := vZ.Lo xor (vV.Lo and vMask);
    vBit := vV.Lo and 1;
    vMask := UInt64RAL(0) - vBit;
    vV.Lo := (vV.Lo shr 1) or (vV.Hi shl 63);
    vV.Hi := (vV.Hi shr 1) xor ($E100000000000000 and vMask);
  end;
  AY := vZ;
end;

/// GHASH of AData (zero-padded to blocks) folded into AY.
procedure GHashData(var AY: TRALGCMWord; const AH: TRALGCMWord; AData: PByte;
  ALength: IntegerRAL);
var
  vBlock: TRALAESBlock;
  vTake: IntegerRAL;
begin
  while ALength > 0 do
  begin
    vTake := ALength;
    if vTake > 16 then
      vTake := 16;
    FillChar(vBlock, SizeOf(vBlock), 0);
    Move(AData^, vBlock[0], vTake);
    GHashStep(AY, LoadWord(vBlock), AH);
    Inc(AData, vTake);
    Dec(ALength, vTake);
  end;
end;

/// GHASH of a (A, C) pair: the two lengths close the hash.
procedure GHashLengths(var AY: TRALGCMWord; const AH: TRALGCMWord;
  ALenA, ALenC: Int64RAL);
var
  vLens: TRALGCMWord;
begin
  vLens.Hi := UInt64RAL(ALenA) * 8;
  vLens.Lo := UInt64RAL(ALenC) * 8;
  GHashStep(AY, vLens, AH);
end;

/// Increments the last 32 bits of the counter block, big-endian.
procedure IncCounter(var ABlock: TRALAESBlock);
var
  vInt: IntegerRAL;
begin
  for vInt := 15 downto 12 do
  begin
    ABlock[vInt] := Byte(ABlock[vInt] + 1);
    if ABlock[vInt] <> 0 then
      Break;
  end;
end;

{ The common part: keys, H, J0, the CTR pass over AInput into AOutput and the
  tag of the ciphertext (AInput when decrypting, AOutput when encrypting). }
procedure GCMCore(const AKey, AIV, AAAD: TBytes; AInput, AOutput: PByte;
  ALength: IntegerRAL; AEncrypting: boolean; var ATag: TRALAESBlock);
var
  vKey: TRALAESKey;
  vInt: IntegerRAL;
  vHBlock, vJ0, vCounter, vStream: TRALAESBlock;
  vH, vY: TRALGCMWord;
  vCipher: PByte;
begin
  if Length(AIV) = 0 then
    raise ERALException.Create('GCM needs a non-empty IV');
  if (Length(AKey) = 0) or not RALAESExpandKey(@AKey[0], Length(AKey), vKey) then
    raise ERALException.Create('AES key must be 16, 24 or 32 bytes');
  FillChar(vHBlock, SizeOf(vHBlock), 0);
  RALAESEncryptECB(vKey, @vHBlock[0], @vHBlock[0], 1);
  vH := LoadWord(vHBlock);
  if Length(AIV) = 12 then
  begin
    Move(AIV[0], vJ0[0], 12);
    vJ0[12] := 0;
    vJ0[13] := 0;
    vJ0[14] := 0;
    vJ0[15] := 1;
  end
  else
  begin
    vY.Hi := 0;
    vY.Lo := 0;
    GHashData(vY, vH, @AIV[0], Length(AIV));
    GHashLengths(vY, vH, 0, Length(AIV));
    StoreWord(vY, vJ0);
  end;
  { CTR pass from J0 + 1 }
  vCounter := vJ0;
  IncCounter(vCounter);
  RALAESCTR32(vKey, @vCounter[0], AInput, AOutput, ALength);
  { the tag: GHASH(A, C) xor E(J0) }
  if AEncrypting then
    vCipher := AOutput
  else
    vCipher := AInput;
  vY.Hi := 0;
  vY.Lo := 0;
  if Length(AAAD) > 0 then
    GHashData(vY, vH, @AAAD[0], Length(AAAD));
  if ALength > 0 then
    GHashData(vY, vH, vCipher, ALength);
  GHashLengths(vY, vH, Length(AAAD), ALength);
  StoreWord(vY, vStream);
  RALAESEncryptECB(vKey, @vJ0[0], @vCounter[0], 1);
  for vInt := 0 to 15 do
    ATag[vInt] := vStream[vInt] xor vCounter[vInt];
  RALAESWipe(vKey);
end;

function RALAESGCMEncrypt(const AKey, AIV, AAAD, APlain: TBytes): TBytes;
var
  vTag: TRALAESBlock;
  vLen: IntegerRAL;
  vDummy: Byte;
begin
  Result := nil;
  vLen := Length(APlain);
  SetLength(Result, vLen + 16);
  vDummy := 0;
  if vLen > 0 then
    GCMCore(AKey, AIV, AAAD, @APlain[0], @Result[0], vLen, True, vTag)
  else
    GCMCore(AKey, AIV, AAAD, @vDummy, @Result[0], 0, True, vTag);
  Move(vTag[0], Result[vLen], 16);
end;

function RALAESGCMDecrypt(const AKey, AIV, AAAD, ACipherTag: TBytes;
  out APlain: TBytes): boolean;
var
  vTag: TRALAESBlock;
  vLen, vInt: IntegerRAL;
  vDiff: Byte;
  vDummy: Byte;
begin
  SetLength(APlain, 0);
  Result := False;
  vLen := Length(ACipherTag) - 16;
  if vLen < 0 then
    Exit;
  SetLength(APlain, vLen);
  vDummy := 0;
  if vLen > 0 then
    GCMCore(AKey, AIV, AAAD, @ACipherTag[0], @APlain[0], vLen, False, vTag)
  else
    GCMCore(AKey, AIV, AAAD, @vDummy, @vDummy, 0, False, vTag);
  vDiff := 0;
  for vInt := 0 to 15 do
    vDiff := vDiff or (vTag[vInt] xor ACipherTag[vLen + vInt]);
  Result := vDiff = 0;
  if not Result then
  begin
    if vLen > 0 then
      FillChar(APlain[0], vLen, 0);
    SetLength(APlain, 0);
  end;
end;

end.
