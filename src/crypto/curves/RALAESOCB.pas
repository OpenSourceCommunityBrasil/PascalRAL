{ AES-OCB (RFC 7253, OCB3) authenticated encryption with 128, 192 and 256-bit
  keys, nonces of 1 to 15 bytes and tags of 1 to 16 bytes (16 by default; OpenPGP
  uses a 15-byte nonce and a 16-byte tag). The blocks go through RALAESCore
  (AES-NI, or a constant-time Pascal AES); the offsets depend only on the
  position of a block, never on the secret data, so nothing is indexed or
  branched on the key or the message. }
unit RALAESOCB;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{ the offsets are plain XORs, and the counter of the stretch is a small integer }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALAESCore;

{ Encrypts APlain under AKey (16, 24 or 32 bytes) and ANonce (1 to 15 bytes),
  authenticating AAAD too. Returns the ciphertext followed by the tag of
  ATagSize bytes (1 to 16). }
function RALAESOCBEncrypt(const AKey, ANonce, AAAD, APlain: TBytes;
  ATagSize: IntegerRAL = 16): TBytes;
{ Decrypts ACipherTag (ciphertext followed by the tag of ATagSize bytes). The tag
  is compared in constant time; when it does not match, returns False and APlain
  is empty. }
function RALAESOCBDecrypt(const AKey, ANonce, AAAD, ACipherTag: TBytes;
  out APlain: TBytes; ATagSize: IntegerRAL = 16): boolean;

implementation

type
  /// One AES block.
  TOCBBlock = array[0..15] of Byte;

  /// The key schedule and the L values of one key.
  TOCBState = record
    Key: TRALAESKey;
    /// L_* (the encryption of zeros), L_$ and L_0 ... L_n.
    LStar: TOCBBlock;
    LDollar: TOCBBlock;
    L: array of TOCBBlock;
  end;

/// Doubling in GF(2^128) (RFC 7253, 2).
procedure DoubleBlock(const AIn: TOCBBlock; out AOut: TOCBBlock);
var
  vInt: IntegerRAL;
  vMask: Byte;
begin
  vMask := Byte(-(AIn[0] shr 7)) and $87;
  for vInt := 0 to 14 do
    AOut[vInt] := Byte((AIn[vInt] shl 1) or (AIn[vInt + 1] shr 7));
  AOut[15] := Byte(AIn[15] shl 1) xor vMask;
end;

/// AOut := AA xor AB.
procedure XorBlock(const AA, AB: TOCBBlock; out AOut: TOCBBlock);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to 15 do
    AOut[vInt] := AA[vInt] xor AB[vInt];
end;

/// Number of trailing zero bits of a block counter (the counter is public).
function NTZ(AIndex: Int64RAL): IntegerRAL;
begin
  Result := 0;
  while (AIndex and 1) = 0 do
  begin
    AIndex := AIndex shr 1;
    Inc(Result);
  end;
end;

procedure InitState(var AState: TOCBState; const AKey: TBytes);
var
  vZero: TOCBBlock;
begin
  if (Length(AKey) <> 16) and (Length(AKey) <> 24) and (Length(AKey) <> 32) then
    raise ERALException.Create('AES-OCB: the key must have 16, 24 or 32 bytes');
  if not RALAESExpandKey(@AKey[0], Length(AKey), AState.Key) then
    raise ERALException.Create('AES-OCB: bad key');
  FillChar(vZero, SizeOf(vZero), 0);
  RALAESEncryptECB(AState.Key, @vZero[0], @AState.LStar[0], 1);
  DoubleBlock(AState.LStar, AState.LDollar);
  SetLength(AState.L, 1);
  DoubleBlock(AState.LDollar, AState.L[0]);
end;

/// L_i, computed on demand.
function GetL(var AState: TOCBState; AIndex: IntegerRAL): TOCBBlock;
begin
  while AIndex >= Length(AState.L) do
  begin
    SetLength(AState.L, Length(AState.L) + 1);
    DoubleBlock(AState.L[High(AState.L) - 1], AState.L[High(AState.L)]);
  end;
  Result := AState.L[AIndex];
end;

/// Offset_0 from the nonce (RFC 7253, 4.2).
procedure InitialOffset(var AState: TOCBState; const ANonce: TBytes; ATagSize: IntegerRAL;
  out AOffset: TOCBBlock);
var
  vNonce, vKtop: TOCBBlock;
  vStretch: array[0..23] of Byte;
  vBottom, vInt, vShift, vByte: IntegerRAL;
begin
  FillChar(vNonce, SizeOf(vNonce), 0);
  { Nonce = num2str(TAGLEN mod 128, 7) || zeros || 1 || N }
  vNonce[0] := Byte(((ATagSize * 8) mod 128) shl 1);
  vNonce[15 - Length(ANonce)] := vNonce[15 - Length(ANonce)] or 1;
  for vInt := 0 to High(ANonce) do
    vNonce[16 - Length(ANonce) + vInt] := ANonce[vInt];
  vBottom := vNonce[15] and $3F;
  vNonce[15] := vNonce[15] and $C0;
  RALAESEncryptECB(AState.Key, @vNonce[0], @vKtop[0], 1);
  for vInt := 0 to 15 do
    vStretch[vInt] := vKtop[vInt];
  for vInt := 0 to 7 do
    vStretch[16 + vInt] := vKtop[vInt] xor vKtop[vInt + 1];
  vByte := vBottom div 8;
  vShift := vBottom mod 8;
  for vInt := 0 to 15 do
  begin
    AOffset[vInt] := Byte(vStretch[vByte + vInt] shl vShift);
    if vShift > 0 then
      AOffset[vInt] := AOffset[vInt] or Byte(vStretch[vByte + vInt + 1] shr (8 - vShift));
  end;
end;

/// HASH(K, A): the authentication of the associated data (RFC 7253, 4.1).
procedure HashAAD(var AState: TOCBState; const AAAD: TBytes; out ASum: TOCBBlock);
var
  vOffset, vIn, vOut, vL: TOCBBlock;
  vBlocks, vInt, vRest: IntegerRAL;
begin
  FillChar(ASum, SizeOf(ASum), 0);
  FillChar(vOffset, SizeOf(vOffset), 0);
  vBlocks := Length(AAAD) div 16;
  for vInt := 1 to vBlocks do
  begin
    vL := GetL(AState, NTZ(vInt));
    XorBlock(vOffset, vL, vOffset);
    Move(AAAD[(vInt - 1) * 16], vIn[0], 16);
    XorBlock(vIn, vOffset, vIn);
    RALAESEncryptECB(AState.Key, @vIn[0], @vOut[0], 1);
    XorBlock(ASum, vOut, ASum);
  end;
  vRest := Length(AAAD) - vBlocks * 16;
  if vRest > 0 then
  begin
    XorBlock(vOffset, AState.LStar, vOffset);
    FillChar(vIn, SizeOf(vIn), 0);
    Move(AAAD[vBlocks * 16], vIn[0], vRest);
    vIn[vRest] := $80;
    XorBlock(vIn, vOffset, vIn);
    RALAESEncryptECB(AState.Key, @vIn[0], @vOut[0], 1);
    XorBlock(ASum, vOut, ASum);
  end;
end;

/// The core of both directions: ADecrypt chooses the block cipher direction.
procedure Process(var AState: TOCBState; const ANonce, AAAD, AIn: TBytes;
  ATagSize: IntegerRAL; ADecrypt: Boolean; out AOut: TBytes; out ATag: TBytes);
var
  vOffset, vChecksum, vBlock, vTmp, vPad, vHash, vL, vTagBlock: TOCBBlock;
  vBlocks, vInt, vRest, vPos: IntegerRAL;
begin
  InitialOffset(AState, ANonce, ATagSize, vOffset);
  FillChar(vChecksum, SizeOf(vChecksum), 0);
  SetLength(AOut, Length(AIn));
  vBlocks := Length(AIn) div 16;
  for vInt := 1 to vBlocks do
  begin
    vL := GetL(AState, NTZ(vInt));
    XorBlock(vOffset, vL, vOffset);
    vPos := (vInt - 1) * 16;
    Move(AIn[vPos], vBlock[0], 16);
    if ADecrypt then
    begin
      XorBlock(vBlock, vOffset, vTmp);
      RALAESDecryptECB(AState.Key, @vTmp[0], @vTmp[0], 1);
      XorBlock(vTmp, vOffset, vTmp);
      XorBlock(vChecksum, vTmp, vChecksum);
    end
    else
    begin
      XorBlock(vChecksum, vBlock, vChecksum);
      XorBlock(vBlock, vOffset, vTmp);
      RALAESEncryptECB(AState.Key, @vTmp[0], @vTmp[0], 1);
      XorBlock(vTmp, vOffset, vTmp);
    end;
    Move(vTmp[0], AOut[vPos], 16);
  end;
  vRest := Length(AIn) - vBlocks * 16;
  if vRest > 0 then
  begin
    vPos := vBlocks * 16;
    XorBlock(vOffset, AState.LStar, vOffset);
    RALAESEncryptECB(AState.Key, @vOffset[0], @vPad[0], 1);
    FillChar(vBlock, SizeOf(vBlock), 0);
    Move(AIn[vPos], vBlock[0], vRest);
    for vInt := 0 to vRest - 1 do
      AOut[vPos + vInt] := AIn[vPos + vInt] xor vPad[vInt];
    if ADecrypt then
      Move(AOut[vPos], vBlock[0], vRest);
    vBlock[vRest] := $80;
    for vInt := vRest + 1 to 15 do
      vBlock[vInt] := 0;
    XorBlock(vChecksum, vBlock, vChecksum);
  end;
  XorBlock(vChecksum, vOffset, vTmp);
  XorBlock(vTmp, AState.LDollar, vTmp);
  RALAESEncryptECB(AState.Key, @vTmp[0], @vTagBlock[0], 1);
  HashAAD(AState, AAAD, vHash);
  XorBlock(vTagBlock, vHash, vTagBlock);
  SetLength(ATag, ATagSize);
  Move(vTagBlock[0], ATag[0], ATagSize);
end;

procedure CheckParams(const ANonce: TBytes; ATagSize: IntegerRAL);
begin
  if (Length(ANonce) < 1) or (Length(ANonce) > 15) then
    raise ERALException.Create('AES-OCB: the nonce must have 1 to 15 bytes');
  if (ATagSize < 1) or (ATagSize > 16) then
    raise ERALException.Create('AES-OCB: the tag must have 1 to 16 bytes');
end;

function RALAESOCBEncrypt(const AKey, ANonce, AAAD, APlain: TBytes;
  ATagSize: IntegerRAL): TBytes;
var
  vState: TOCBState;
  vOut, vTag: TBytes;
begin
  Result := nil;
  CheckParams(ANonce, ATagSize);
  InitState(vState, AKey);
  try
    Process(vState, ANonce, AAAD, APlain, ATagSize, False, vOut, vTag);
    SetLength(Result, Length(vOut) + ATagSize);
    if Length(vOut) > 0 then
      Move(vOut[0], Result[0], Length(vOut));
    Move(vTag[0], Result[Length(vOut)], ATagSize);
  finally
    RALAESWipe(vState.Key);
  end;
end;

function RALAESOCBDecrypt(const AKey, ANonce, AAAD, ACipherTag: TBytes;
  out APlain: TBytes; ATagSize: IntegerRAL): boolean;
var
  vState: TOCBState;
  vCipher, vTag, vOut: TBytes;
  vDiff: Byte;
  vInt: IntegerRAL;
begin
  CheckParams(ANonce, ATagSize);
  SetLength(APlain, 0);
  Result := False;
  if Length(ACipherTag) < ATagSize then
    Exit;
  InitState(vState, AKey);
  try
    SetLength(vCipher, Length(ACipherTag) - ATagSize);
    if Length(vCipher) > 0 then
      Move(ACipherTag[0], vCipher[0], Length(vCipher));
    Process(vState, ANonce, AAAD, vCipher, ATagSize, True, vOut, vTag);
    vDiff := 0;
    for vInt := 0 to ATagSize - 1 do
      vDiff := vDiff or (vTag[vInt] xor ACipherTag[Length(vCipher) + vInt]);
    Result := vDiff = 0;
    if Result then
      APlain := vOut
    else if Length(vOut) > 0 then
      FillChar(vOut[0], Length(vOut), 0);
  finally
    RALAESWipe(vState.Key);
  end;
end;

end.
