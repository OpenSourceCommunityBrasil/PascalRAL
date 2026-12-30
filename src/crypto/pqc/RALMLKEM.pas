/// ML-KEM (FIPS 203): the lattice key encapsulation mechanism, pure Pascal, no library.
unit RALMLKEM;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{ the arithmetic is modulo 3329 inside 32-bit words that never overflow; the
  checks are off as in the other crypto units }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALTools, RALSHA3;

type
  /// The three parameter sets of FIPS 203.
  TRALMLKEMParam = (mlkem512, mlkem768, mlkem1024);

/// Size in bytes of the encapsulation key of a parameter set.
function RALMLKEMEncapsKeySize(AParam: TRALMLKEMParam): IntegerRAL;
/// Size in bytes of the (expanded) decapsulation key of a parameter set.
function RALMLKEMDecapsKeySize(AParam: TRALMLKEMParam): IntegerRAL;
/// Size in bytes of the ciphertext of a parameter set.
function RALMLKEMCipherSize(AParam: TRALMLKEMParam): IntegerRAL;

{ ML-KEM.KeyGen_internal: the seed is D (32 bytes) and Z (32 bytes); the keys are
  the encapsulation key and the expanded decapsulation key of FIPS 203. }
procedure RALMLKEMKeyGenInternal(AParam: TRALMLKEMParam; const AD, AZ: TBytes;
  out AEncapsKey, ADecapsKey: TBytes);
{ ML-KEM.KeyGen with a random seed; ASeed is D || Z, the form to store a private
  key in (the expanded one is rebuilt from it by RALMLKEMKeyGenInternal). }
procedure RALMLKEMGenerateKeyPair(AParam: TRALMLKEMParam; out AEncapsKey,
  ADecapsKey, ASeed: TBytes);
/// ML-KEM.Encaps_internal with the message M (32 bytes, the randomness).
procedure RALMLKEMEncapsInternal(AParam: TRALMLKEMParam; const AEncapsKey, AM: TBytes;
  out ASharedKey, ACipher: TBytes);
{ ML-KEM.Encaps with random bytes: checks the key first (FIPS 203 section 7.2). }
procedure RALMLKEMEncaps(AParam: TRALMLKEMParam; const AEncapsKey: TBytes;
  out ASharedKey, ACipher: TBytes);
{ ML-KEM.Decaps: checks the sizes and the key (section 7.3). A forged
  ciphertext gives a pseudo-random key, never an error (implicit rejection). }
function RALMLKEMDecaps(AParam: TRALMLKEMParam; const ADecapsKey,
  ACipher: TBytes): TBytes;
/// The modulus check of FIPS 203 section 7.2 on an encapsulation key.
function RALMLKEMCheckEncapsKey(AParam: TRALMLKEMParam; const AEncapsKey: TBytes): boolean;

implementation

const
  Q = 3329;

type
  TPoly = array[0..255] of Cardinal;
  TPolyVec = array of TPoly;

  TKParams = record
    K, Eta1, Eta2, Du, Dv: IntegerRAL;
  end;

var
  { zeta^BitRev7(i) and zeta^(2*BitRev7(i)+1) mod q, zeta = 17: public constants }
  GZetas: array[0..127] of Cardinal;
  GGammas: array[0..127] of Cardinal;
  GReady: boolean = False;

const
  { floor(2^32 / q) and ceil(2^45 / q): Barrett and the division of Compress }
  BarrettM = 1290167;
  DivM = 10569051394;

function Params(AParam: TRALMLKEMParam): TKParams;
begin
  case AParam of
    mlkem512: begin Result.K := 2; Result.Eta1 := 3; Result.Eta2 := 2; Result.Du := 10; Result.Dv := 4; end;
    mlkem768: begin Result.K := 3; Result.Eta1 := 2; Result.Eta2 := 2; Result.Du := 10; Result.Dv := 4; end;
  else
    begin Result.K := 4; Result.Eta1 := 2; Result.Eta2 := 2; Result.Du := 11; Result.Dv := 5; end;
  end;
end;

{ x mod q for x < 2^32, no division and no branch }
function Reduce(AValue: Cardinal): Cardinal; inline;
var
  vQ, vR: Cardinal;
begin
  vQ := Cardinal((UInt64(AValue) * BarrettM) shr 32);
  vR := AValue - vQ * Q;
  // vR < 2q: subtract q once, by mask
  vR := vR - (Q and Cardinal(0 - Cardinal(Cardinal(vR - Q) shr 31 xor 1)));
  Result := vR;
end;

{ floor(x / q) for x < 2^24 }
function DivQ(AValue: Cardinal): Cardinal; inline;
begin
  Result := Cardinal((UInt64(AValue) * UInt64(DivM)) shr 45);
end;

function BitRev7(AValue: IntegerRAL): IntegerRAL;
var
  I: IntegerRAL;
begin
  Result := 0;
  for I := 0 to 6 do
    if (AValue shr I) and 1 = 1 then
      Result := Result or (1 shl (6 - I));
end;

function PowQ(ABase: Cardinal; AExp: IntegerRAL): Cardinal;
begin
  Result := 1;
  while AExp > 0 do
  begin
    if AExp and 1 = 1 then
      Result := (Result * ABase) mod Q;
    ABase := (ABase * ABase) mod Q;
    AExp := AExp shr 1;
  end;
end;

procedure Init;
var
  I: IntegerRAL;
begin
  if GReady then
    Exit;
  for I := 0 to 127 do
  begin
    GZetas[I] := PowQ(17, BitRev7(I));
    GGammas[I] := PowQ(17, 2 * BitRev7(I) + 1);
  end;
  GReady := True;
end;

procedure NTT(var F: TPoly);
var
  vK, vLen, vStart, J: IntegerRAL;
  vZ, vT: Cardinal;
begin
  vK := 1;
  vLen := 128;
  while vLen >= 2 do
  begin
    vStart := 0;
    while vStart < 256 do
    begin
      vZ := GZetas[vK];
      Inc(vK);
      for J := vStart to vStart + vLen - 1 do
      begin
        vT := Reduce(vZ * F[J + vLen]);
        F[J + vLen] := Reduce(F[J] + Q - vT);
        F[J] := Reduce(F[J] + vT);
      end;
      Inc(vStart, 2 * vLen);
    end;
    vLen := vLen shr 1;
  end;
end;

procedure InvNTT(var F: TPoly);
var
  vK, vLen, vStart, J: IntegerRAL;
  vZ, vT: Cardinal;
begin
  vK := 127;
  vLen := 2;
  while vLen <= 128 do
  begin
    vStart := 0;
    while vStart < 256 do
    begin
      vZ := GZetas[vK];
      Dec(vK);
      for J := vStart to vStart + vLen - 1 do
      begin
        vT := F[J];
        F[J] := Reduce(vT + F[J + vLen]);
        F[J + vLen] := Reduce(vZ * Reduce(F[J + vLen] + Q - vT));
      end;
      Inc(vStart, 2 * vLen);
    end;
    vLen := vLen shl 1;
  end;
  for J := 0 to 255 do
    F[J] := Reduce(F[J] * 3303);
end;

{ H := H + F*G in the NTT domain (the sum is reduced once per product) }
procedure MulAdd(var H: TPoly; const F, G: TPoly);
var
  I: IntegerRAL;
  vC0, vC1: Cardinal;
begin
  for I := 0 to 127 do
  begin
    vC0 := Reduce(F[2 * I] * G[2 * I]) + Reduce(Reduce(F[2 * I + 1] * G[2 * I + 1]) * GGammas[I]);
    vC1 := F[2 * I] * G[2 * I + 1] + F[2 * I + 1] * G[2 * I];
    H[2 * I] := Reduce(H[2 * I] + vC0);
    H[2 * I + 1] := Reduce(H[2 * I + 1] + Reduce(vC1));
  end;
end;

procedure PolyAdd(var A: TPoly; const B: TPoly);
var
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    A[I] := Reduce(A[I] + B[I]);
end;

procedure PolyClear(var A: TPoly);
begin
  FillChar(A, SizeOf(A), 0);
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

procedure Wipe(var A: TBytes);
begin
  if Length(A) > 0 then
    FillChar(A[0], Length(A), 0);
end;

{ SampleNTT (algorithm 7): rejection sampling on public bytes }
procedure SampleNTT(const ASeed: TBytes; AI, AJ: Byte; var F: TPoly);
var
  vX: TRALSHAKE;
  vIn: TBytes;
  vBuf: array[0..2] of Byte;
  vJ: IntegerRAL;
  vD1, vD2: Cardinal;
begin
  SetLength(vIn, 34);
  Move(ASeed[0], vIn[0], 32);
  vIn[32] := AI;
  vIn[33] := AJ;
  vX := TRALSHAKE.Create(128);
  try
    vX.Absorb(vIn);
    vJ := 0;
    while vJ < 256 do
    begin
      vX.Squeeze(@vBuf[0], 3);
      vD1 := vBuf[0] + 256 * Cardinal(vBuf[1] and 15);
      vD2 := (vBuf[1] shr 4) + 16 * Cardinal(vBuf[2]);
      if vD1 < Q then
      begin
        F[vJ] := vD1;
        Inc(vJ);
      end;
      if (vD2 < Q) and (vJ < 256) then
      begin
        F[vJ] := vD2;
        Inc(vJ);
      end;
    end;
  finally
    vX.Free;
  end;
end;

{ PRF_eta(s, b) = SHAKE256(s || b, 64 eta) and the centered binomial sampling
  (algorithm 8): only arithmetic on the secret bits }
procedure SamplePolyCBD(const ASeed: TBytes; AB: Byte; AEta: IntegerRAL; var F: TPoly);
var
  vIn, vOut: TBytes;
  I, J: IntegerRAL;
  vX, vY: Cardinal;
  vBit: IntegerRAL;
begin
  SetLength(vIn, 33);
  Move(ASeed[0], vIn[0], 32);
  vIn[32] := AB;
  vOut := RALSHAKE256(vIn, 64 * AEta);
  for I := 0 to 255 do
  begin
    vX := 0;
    vY := 0;
    for J := 0 to AEta - 1 do
    begin
      vBit := 2 * I * AEta + J;
      vX := vX + ((vOut[vBit shr 3] shr (vBit and 7)) and 1);
      vBit := 2 * I * AEta + AEta + J;
      vY := vY + ((vOut[vBit shr 3] shr (vBit and 7)) and 1);
    end;
    F[I] := Reduce(vX + Q - vY);
  end;
  Wipe(vOut);
  Wipe(vIn);
end;

{ ByteEncode_d / ByteDecode_d (algorithms 5 and 6) }
procedure ByteEncode(const F: TPoly; ABits: IntegerRAL; AOut: PByte);
var
  I: IntegerRAL;
  vAcc: UInt64;
  vNum: IntegerRAL;
begin
  vAcc := 0;
  vNum := 0;
  for I := 0 to 255 do
  begin
    vAcc := vAcc or (UInt64(F[I]) shl vNum);
    Inc(vNum, ABits);
    while vNum >= 8 do
    begin
      AOut^ := Byte(vAcc);
      Inc(AOut);
      vAcc := vAcc shr 8;
      Dec(vNum, 8);
    end;
  end;
end;

procedure ByteDecode(AIn: PByte; ABits: IntegerRAL; var F: TPoly);
var
  I: IntegerRAL;
  vAcc: UInt64;
  vNum: IntegerRAL;
  vMask: UInt64;
begin
  vAcc := 0;
  vNum := 0;
  vMask := (UInt64(1) shl ABits) - 1;
  for I := 0 to 255 do
  begin
    while vNum < ABits do
    begin
      vAcc := vAcc or (UInt64(AIn^) shl vNum);
      Inc(AIn);
      Inc(vNum, 8);
    end;
    F[I] := Cardinal(vAcc and vMask);
    vAcc := vAcc shr ABits;
    Dec(vNum, ABits);
  end;
end;

{ Compress_d: round(2^d x / q) mod 2^d, with no division of a secret }
function Compress(AValue: Cardinal; ABits: IntegerRAL): Cardinal; inline;
begin
  Result := DivQ((AValue shl ABits) + (Q div 2)) and ((Cardinal(1) shl ABits) - 1);
end;

function Decompress(AValue: Cardinal; ABits: IntegerRAL): Cardinal; inline;
begin
  Result := (AValue * Q + (Cardinal(1) shl (ABits - 1))) shr ABits;
end;

procedure EncodeCompressed(const F: TPoly; ABits: IntegerRAL; AOut: PByte);
var
  vT: TPoly;
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    vT[I] := Compress(F[I], ABits);
  ByteEncode(vT, ABits, AOut);
end;

procedure DecodeDecompressed(AIn: PByte; ABits: IntegerRAL; var F: TPoly);
var
  I: IntegerRAL;
begin
  ByteDecode(AIn, ABits, F);
  for I := 0 to 255 do
    F[I] := Decompress(F[I], ABits);
end;

function SHA3_512Of(const A: TBytes): TBytes;
begin
  Result := RALSHA3_512(A);
end;

{ the matrix A-hat as K*K polynomials, row-major; ATrans builds it transposed }
procedure ExpandMatrix(const ARho: TBytes; AK: IntegerRAL; ATransposed: boolean;
  var AMat: TPolyVec);
var
  I, J: IntegerRAL;
begin
  SetLength(AMat, AK * AK);
  for I := 0 to AK - 1 do
    for J := 0 to AK - 1 do
      if ATransposed then
        SampleNTT(ARho, I, J, AMat[I * AK + J])
      else
        SampleNTT(ARho, J, I, AMat[I * AK + J]);
end;

procedure WipeVec(var V: TPolyVec);
begin
  if Length(V) > 0 then
    FillChar(V[0], Length(V) * SizeOf(TPoly), 0);
end;

{ K-PKE.KeyGen (algorithm 13) }
procedure PKEKeyGen(const AP: TKParams; const AD: TBytes; out AEk, ADk: TBytes);
var
  vIn, vG, vRho, vSigma: TBytes;
  vA: TPolyVec;
  vS, vE, vT: TPolyVec;
  I, J, vN: IntegerRAL;
begin
  SetLength(vIn, 33);
  Move(AD[0], vIn[0], 32);
  vIn[32] := AP.K;
  vG := SHA3_512Of(vIn);
  SetLength(vRho, 32);
  SetLength(vSigma, 32);
  Move(vG[0], vRho[0], 32);
  Move(vG[32], vSigma[0], 32);
  ExpandMatrix(vRho, AP.K, False, vA);
  SetLength(vS, AP.K);
  SetLength(vE, AP.K);
  SetLength(vT, AP.K);
  vN := 0;
  for I := 0 to AP.K - 1 do
  begin
    SamplePolyCBD(vSigma, vN, AP.Eta1, vS[I]);
    Inc(vN);
  end;
  for I := 0 to AP.K - 1 do
  begin
    SamplePolyCBD(vSigma, vN, AP.Eta1, vE[I]);
    Inc(vN);
  end;
  for I := 0 to AP.K - 1 do
  begin
    NTT(vS[I]);
    NTT(vE[I]);
  end;
  for I := 0 to AP.K - 1 do
  begin
    PolyClear(vT[I]);
    for J := 0 to AP.K - 1 do
      MulAdd(vT[I], vA[I * AP.K + J], vS[J]);
    PolyAdd(vT[I], vE[I]);
  end;
  SetLength(AEk, 384 * AP.K + 32);
  SetLength(ADk, 384 * AP.K);
  for I := 0 to AP.K - 1 do
  begin
    ByteEncode(vT[I], 12, @AEk[384 * I]);
    ByteEncode(vS[I], 12, @ADk[384 * I]);
  end;
  Move(vRho[0], AEk[384 * AP.K], 32);
  Wipe(vG);
  Wipe(vSigma);
  Wipe(vIn);
  WipeVec(vS);
  WipeVec(vE);
end;

{ K-PKE.Encrypt (algorithm 14) }
function PKEEncrypt(const AP: TKParams; const AEk, AM, AR: TBytes): TBytes;
var
  vRho: TBytes;
  vA: TPolyVec;
  vT, vY, vE1, vU: TPolyVec;
  vE2, vV, vMu: TPoly;
  I, J, vN, vC1: IntegerRAL;
begin
  Result := nil;
  SetLength(vRho, 32);
  Move(AEk[384 * AP.K], vRho[0], 32);
  SetLength(vT, AP.K);
  for I := 0 to AP.K - 1 do
    ByteDecode(@AEk[384 * I], 12, vT[I]);
  ExpandMatrix(vRho, AP.K, True, vA);
  SetLength(vY, AP.K);
  SetLength(vE1, AP.K);
  SetLength(vU, AP.K);
  vN := 0;
  for I := 0 to AP.K - 1 do
  begin
    SamplePolyCBD(AR, vN, AP.Eta1, vY[I]);
    Inc(vN);
  end;
  for I := 0 to AP.K - 1 do
  begin
    SamplePolyCBD(AR, vN, AP.Eta2, vE1[I]);
    Inc(vN);
  end;
  SamplePolyCBD(AR, vN, AP.Eta2, vE2);
  for I := 0 to AP.K - 1 do
    NTT(vY[I]);
  for I := 0 to AP.K - 1 do
  begin
    PolyClear(vU[I]);
    for J := 0 to AP.K - 1 do
      MulAdd(vU[I], vA[I * AP.K + J], vY[J]);
    InvNTT(vU[I]);
    PolyAdd(vU[I], vE1[I]);
  end;
  // mu = Decompress_1(ByteDecode_1(m))
  for I := 0 to 255 do
    vMu[I] := Decompress((AM[I shr 3] shr (I and 7)) and 1, 1);
  PolyClear(vV);
  for J := 0 to AP.K - 1 do
    MulAdd(vV, vT[J], vY[J]);
  InvNTT(vV);
  PolyAdd(vV, vE2);
  PolyAdd(vV, vMu);
  vC1 := 32 * AP.Du;
  SetLength(Result, AP.K * vC1 + 32 * AP.Dv);
  for I := 0 to AP.K - 1 do
    EncodeCompressed(vU[I], AP.Du, @Result[I * vC1]);
  EncodeCompressed(vV, AP.Dv, @Result[AP.K * vC1]);
  FillChar(vMu, SizeOf(vMu), 0);
  WipeVec(vY);
  WipeVec(vE1);
  Wipe(vRho);
end;

{ K-PKE.Decrypt (algorithm 15) }
function PKEDecrypt(const AP: TKParams; const ADk, AC: TBytes): TBytes;
var
  vU: TPolyVec;
  vS: TPolyVec;
  vV, vW: TPoly;
  I, vC1: IntegerRAL;
  vBit: Cardinal;
begin
  Result := nil;
  vC1 := 32 * AP.Du;
  SetLength(vU, AP.K);
  SetLength(vS, AP.K);
  for I := 0 to AP.K - 1 do
  begin
    DecodeDecompressed(@AC[I * vC1], AP.Du, vU[I]);
    NTT(vU[I]);
    ByteDecode(@ADk[384 * I], 12, vS[I]);
  end;
  DecodeDecompressed(@AC[AP.K * vC1], AP.Dv, vV);
  PolyClear(vW);
  for I := 0 to AP.K - 1 do
    MulAdd(vW, vS[I], vU[I]);
  InvNTT(vW);
  SetLength(Result, 32);
  FillChar(Result[0], 32, 0);
  for I := 0 to 255 do
  begin
    vBit := Compress(Reduce(vV[I] + Q - vW[I]), 1);
    Result[I shr 3] := Result[I shr 3] or Byte(vBit shl (I and 7));
  end;
  WipeVec(vS);
  FillChar(vW, SizeOf(vW), 0);
end;

function RALMLKEMEncapsKeySize(AParam: TRALMLKEMParam): IntegerRAL;
begin
  Result := 384 * Params(AParam).K + 32;
end;

function RALMLKEMDecapsKeySize(AParam: TRALMLKEMParam): IntegerRAL;
begin
  Result := 768 * Params(AParam).K + 96;
end;

function RALMLKEMCipherSize(AParam: TRALMLKEMParam): IntegerRAL;
var
  vP: TKParams;
begin
  vP := Params(AParam);
  Result := 32 * (vP.Du * vP.K + vP.Dv);
end;

function RALMLKEMCheckEncapsKey(AParam: TRALMLKEMParam; const AEncapsKey: TBytes): boolean;
var
  vP: TKParams;
  vF: TPoly;
  vBack: array[0..383] of Byte;
  I, J: IntegerRAL;
  vDiff: Cardinal;
begin
  Init;
  vP := Params(AParam);
  Result := Length(AEncapsKey) = 384 * vP.K + 32;
  if not Result then
    Exit;
  vDiff := 0;
  for I := 0 to vP.K - 1 do
  begin
    ByteDecode(@AEncapsKey[384 * I], 12, vF);
    for J := 0 to 255 do
      vF[J] := Reduce(vF[J]);
    ByteEncode(vF, 12, @vBack[0]);
    for J := 0 to 383 do
      vDiff := vDiff or (vBack[J] xor AEncapsKey[384 * I + J]);
  end;
  Result := vDiff = 0;
end;

procedure RALMLKEMKeyGenInternal(AParam: TRALMLKEMParam; const AD, AZ: TBytes;
  out AEncapsKey, ADecapsKey: TBytes);
var
  vP: TKParams;
  vDkPke, vH: TBytes;
begin
  Init;
  if (Length(AD) <> 32) or (Length(AZ) <> 32) then
    raise ERALException.Create('ML-KEM needs a 32-byte d and a 32-byte z');
  vP := Params(AParam);
  PKEKeyGen(vP, AD, AEncapsKey, vDkPke);
  vH := RALSHA3_256(AEncapsKey);
  ADecapsKey := Cat(Cat(vDkPke, AEncapsKey), Cat(vH, AZ));
  Wipe(vDkPke);
end;

procedure RALMLKEMGenerateKeyPair(AParam: TRALMLKEMParam; out AEncapsKey,
  ADecapsKey, ASeed: TBytes);
var
  vD, vZ: TBytes;
begin
  ASeed := RandomBytes(64);
  SetLength(vD, 32);
  SetLength(vZ, 32);
  Move(ASeed[0], vD[0], 32);
  Move(ASeed[32], vZ[0], 32);
  RALMLKEMKeyGenInternal(AParam, vD, vZ, AEncapsKey, ADecapsKey);
  Wipe(vD);
  Wipe(vZ);
end;

procedure RALMLKEMEncapsInternal(AParam: TRALMLKEMParam; const AEncapsKey, AM: TBytes;
  out ASharedKey, ACipher: TBytes);
var
  vP: TKParams;
  vG, vR: TBytes;
begin
  Init;
  vP := Params(AParam);
  if (Length(AEncapsKey) <> 384 * vP.K + 32) or (Length(AM) <> 32) then
    raise ERALException.Create('ML-KEM: wrong size of the encapsulation key or message');
  vG := SHA3_512Of(Cat(AM, RALSHA3_256(AEncapsKey)));
  SetLength(ASharedKey, 32);
  SetLength(vR, 32);
  Move(vG[0], ASharedKey[0], 32);
  Move(vG[32], vR[0], 32);
  ACipher := PKEEncrypt(vP, AEncapsKey, AM, vR);
  Wipe(vG);
  Wipe(vR);
end;

procedure RALMLKEMEncaps(AParam: TRALMLKEMParam; const AEncapsKey: TBytes;
  out ASharedKey, ACipher: TBytes);
var
  vM: TBytes;
begin
  if not RALMLKEMCheckEncapsKey(AParam, AEncapsKey) then
    raise ERALException.Create('ML-KEM: invalid encapsulation key');
  vM := RandomBytes(32);
  RALMLKEMEncapsInternal(AParam, AEncapsKey, vM, ASharedKey, ACipher);
  Wipe(vM);
end;

function RALMLKEMDecaps(AParam: TRALMLKEMParam; const ADecapsKey,
  ACipher: TBytes): TBytes;
var
  vP: TKParams;
  vDkPke, vEk, vH, vZ, vM, vG, vR, vC2, vBar: TBytes;
  vOff, I: IntegerRAL;
  vDiff, vEq: Cardinal;
  vMask: Byte;
begin
  Result := nil;
  Init;
  vP := Params(AParam);
  if (Length(ACipher) <> RALMLKEMCipherSize(AParam)) or
     (Length(ADecapsKey) <> 768 * vP.K + 96) then
    raise ERALException.Create('ML-KEM: wrong size of the decapsulation key or ciphertext');
  vOff := 384 * vP.K;
  vDkPke := Copy(ADecapsKey, 0, vOff);
  vEk := Copy(ADecapsKey, vOff, 384 * vP.K + 32);
  vOff := vOff + 384 * vP.K + 32;
  vH := Copy(ADecapsKey, vOff, 32);
  vZ := Copy(ADecapsKey, vOff + 32, 32);
  // the hash stored in the key must be the key's own (section 7.3)
  vG := RALSHA3_256(vEk);
  vDiff := 0;
  for I := 0 to 31 do
    vDiff := vDiff or (vG[I] xor vH[I]);
  if vDiff <> 0 then
    raise ERALException.Create('ML-KEM: invalid decapsulation key');

  vM := PKEDecrypt(vP, vDkPke, ACipher);
  vG := SHA3_512Of(Cat(vM, vH));
  SetLength(vR, 32);
  Move(vG[32], vR[0], 32);
  vC2 := PKEEncrypt(vP, vEk, vM, vR);
  vBar := RALSHAKE256(Cat(vZ, ACipher), 32);

  vDiff := 0;
  for I := 0 to High(ACipher) do
    vDiff := vDiff or (ACipher[I] xor vC2[I]);
  // vEq is 1 when the ciphertexts are equal, 0 otherwise
  vEq := Cardinal(vDiff - 1) shr 31;
  vMask := Byte(0 - vEq);
  SetLength(Result, 32);
  for I := 0 to 31 do
    Result[I] := (vG[I] and vMask) or (vBar[I] and not vMask);

  Wipe(vDkPke);
  Wipe(vM);
  Wipe(vG);
  Wipe(vR);
  Wipe(vBar);
  Wipe(vZ);
end;

end.
