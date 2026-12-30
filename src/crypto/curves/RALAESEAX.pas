{ AES-EAX (Bellare, Rogaway and Wagner) authenticated encryption with 128, 192 and
  256-bit keys, any nonce length and a tag of 1 to 16 bytes (16 by default; OpenPGP
  uses a 16-byte nonce). CTR and OMAC run on RALAESCore (AES-NI, or a
  constant-time Pascal AES): nothing is indexed or branched on the key or the
  message. }
unit RALAESEAX;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALAESCore;

{ Encrypts APlain under AKey (16, 24 or 32 bytes) and ANonce (any length, at
  least one byte), authenticating AAAD (the header) too. Returns the ciphertext
  followed by the tag of ATagSize bytes (1 to 16). }
function RALAESEAXEncrypt(const AKey, ANonce, AAAD, APlain: TBytes;
  ATagSize: IntegerRAL = 16): TBytes;
{ Decrypts ACipherTag (ciphertext followed by the tag). The tag is compared in
  constant time; when it does not match, returns False and APlain is empty. }
function RALAESEAXDecrypt(const AKey, ANonce, AAAD, ACipherTag: TBytes;
  out APlain: TBytes; ATagSize: IntegerRAL = 16): boolean;

implementation

type
  /// One AES block.
  TEAXBlock = array[0..15] of Byte;

/// Doubling in GF(2^128) for the OMAC subkeys.
procedure DoubleBlock(const AIn: TEAXBlock; out AOut: TEAXBlock);
var
  vInt: IntegerRAL;
  vMask: Byte;
begin
  vMask := Byte(0 - (AIn[0] shr 7)) and $87;
  for vInt := 0 to 14 do
    AOut[vInt] := Byte((AIn[vInt] shl 1) or (AIn[vInt + 1] shr 7));
  AOut[15] := Byte(AIn[15] shl 1) xor vMask;
end;

/// OMAC^t (CMAC of a block holding t followed by the message).
function OMAC(const AKey: TRALAESKey; ATag: Byte; const AData: TBytes): TEAXBlock;
var
  vZero, vL, vK1, vK2, vX, vBlock: TEAXBlock;
  vMsg: TBytes;
  vLen, vBlocks, vInt, vJ: IntegerRAL;
begin
  FillChar(vZero, SizeOf(vZero), 0);
  RALAESEncryptECB(AKey, @vZero[0], @vL[0], 1);
  DoubleBlock(vL, vK1);
  DoubleBlock(vK1, vK2);
  vLen := Length(AData) + 16;
  SetLength(vMsg, vLen);
  FillChar(vMsg[0], 16, 0);
  vMsg[15] := ATag;
  if Length(AData) > 0 then
    Move(AData[0], vMsg[16], Length(AData));
  vBlocks := (vLen + 15) div 16;
  FillChar(vX, SizeOf(vX), 0);
  for vInt := 0 to vBlocks - 2 do
  begin
    for vJ := 0 to 15 do
      vBlock[vJ] := vX[vJ] xor vMsg[vInt * 16 + vJ];
    RALAESEncryptECB(AKey, @vBlock[0], @vX[0], 1);
  end;
  { the last block: complete, xor K1; incomplete, padded with 10..0 and xor K2 }
  FillChar(vBlock, SizeOf(vBlock), 0);
  vJ := vLen - (vBlocks - 1) * 16;
  Move(vMsg[(vBlocks - 1) * 16], vBlock[0], vJ);
  if vJ = 16 then
    for vInt := 0 to 15 do
      vBlock[vInt] := vBlock[vInt] xor vK1[vInt]
  else
  begin
    vBlock[vJ] := $80;
    for vInt := 0 to 15 do
      vBlock[vInt] := vBlock[vInt] xor vK2[vInt];
  end;
  for vInt := 0 to 15 do
    vBlock[vInt] := vBlock[vInt] xor vX[vInt];
  RALAESEncryptECB(AKey, @vBlock[0], @Result[0], 1);
end;

/// CTR with a 128-bit big-endian counter starting at AStart.
procedure CTRCrypt(const AKey: TRALAESKey; const AStart: TEAXBlock; const AIn: TBytes;
  out AOut: TBytes);
var
  vCtr, vKS: TEAXBlock;
  vPos, vInt, vN: IntegerRAL;
begin
  SetLength(AOut, Length(AIn));
  vCtr := AStart;
  vPos := 0;
  while vPos < Length(AIn) do
  begin
    RALAESEncryptECB(AKey, @vCtr[0], @vKS[0], 1);
    vN := Length(AIn) - vPos;
    if vN > 16 then
      vN := 16;
    for vInt := 0 to vN - 1 do
      AOut[vPos + vInt] := AIn[vPos + vInt] xor vKS[vInt];
    Inc(vPos, vN);
    vInt := 15;
    while vInt >= 0 do
    begin
      vCtr[vInt] := Byte(vCtr[vInt] + 1);
      if vCtr[vInt] <> 0 then
        Break;
      Dec(vInt);
    end;
  end;
end;

procedure CheckParams(const AKey, ANonce: TBytes; ATagSize: IntegerRAL);
begin
  if (Length(AKey) <> 16) and (Length(AKey) <> 24) and (Length(AKey) <> 32) then
    raise ERALException.Create('AES-EAX: the key must have 16, 24 or 32 bytes');
  if Length(ANonce) < 1 then
    raise ERALException.Create('AES-EAX: the nonce must not be empty');
  if (ATagSize < 1) or (ATagSize > 16) then
    raise ERALException.Create('AES-EAX: the tag must have 1 to 16 bytes');
end;

/// The tag block: OMAC^0(N) xor OMAC^1(H) xor OMAC^2(C).
function TagOf(const AKey: TRALAESKey; const ANonce: TEAXBlock; const AAAD, ACipher: TBytes): TEAXBlock;
var
  vH, vC: TEAXBlock;
  vInt: IntegerRAL;
begin
  vH := OMAC(AKey, 1, AAAD);
  vC := OMAC(AKey, 2, ACipher);
  for vInt := 0 to 15 do
    Result[vInt] := ANonce[vInt] xor vH[vInt] xor vC[vInt];
end;

function RALAESEAXEncrypt(const AKey, ANonce, AAAD, APlain: TBytes;
  ATagSize: IntegerRAL): TBytes;
var
  vKey: TRALAESKey;
  vN, vTag: TEAXBlock;
  vCipher: TBytes;
begin
  Result := nil;
  CheckParams(AKey, ANonce, ATagSize);
  RALAESExpandKey(@AKey[0], Length(AKey), vKey);
  try
    vN := OMAC(vKey, 0, ANonce);
    CTRCrypt(vKey, vN, APlain, vCipher);
    vTag := TagOf(vKey, vN, AAAD, vCipher);
    SetLength(Result, Length(vCipher) + ATagSize);
    if Length(vCipher) > 0 then
      Move(vCipher[0], Result[0], Length(vCipher));
    Move(vTag[0], Result[Length(vCipher)], ATagSize);
  finally
    RALAESWipe(vKey);
  end;
end;

function RALAESEAXDecrypt(const AKey, ANonce, AAAD, ACipherTag: TBytes;
  out APlain: TBytes; ATagSize: IntegerRAL): boolean;
var
  vKey: TRALAESKey;
  vN, vTag: TEAXBlock;
  vCipher, vOut: TBytes;
  vDiff: Byte;
  vInt: IntegerRAL;
begin
  CheckParams(AKey, ANonce, ATagSize);
  SetLength(APlain, 0);
  Result := False;
  if Length(ACipherTag) < ATagSize then
    Exit;
  RALAESExpandKey(@AKey[0], Length(AKey), vKey);
  try
    SetLength(vCipher, Length(ACipherTag) - ATagSize);
    if Length(vCipher) > 0 then
      Move(ACipherTag[0], vCipher[0], Length(vCipher));
    vN := OMAC(vKey, 0, ANonce);
    vTag := TagOf(vKey, vN, AAAD, vCipher);
    vDiff := 0;
    for vInt := 0 to ATagSize - 1 do
      vDiff := vDiff or (vTag[vInt] xor ACipherTag[Length(vCipher) + vInt]);
    Result := vDiff = 0;
    if Result then
    begin
      CTRCrypt(vKey, vN, vCipher, vOut);
      APlain := vOut;
    end;
  finally
    RALAESWipe(vKey);
  end;
end;

end.
