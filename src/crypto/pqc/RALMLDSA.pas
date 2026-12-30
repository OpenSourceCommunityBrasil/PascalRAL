/// ML-DSA (FIPS 204): the lattice digital signature algorithm, pure Pascal, no library.
unit RALMLDSA;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{ the arithmetic wraps by design (Montgomery reduction on 32-bit words) }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALTools, RALSHA3, RALSHA2_32, RALSHA2_64;

type
  /// The three parameter sets of FIPS 204.
  TRALMLDSAParam = (mldsa44, mldsa65, mldsa87);

  { The pre-hash functions of HashML-DSA (FIPS 204 algorithm 4); the digest
    is part of the signed message together with the function's OID. }
  TRALMLDSAPreHash = (mdhSHA224, mdhSHA256, mdhSHA384, mdhSHA512, mdhSHA512_224,
    mdhSHA512_256, mdhSHA3_224, mdhSHA3_256, mdhSHA3_384, mdhSHA3_512,
    mdhSHAKE128, mdhSHAKE256);

/// Size in bytes of the public key.
function RALMLDSAPublicKeySize(AParam: TRALMLDSAParam): IntegerRAL;
/// Size in bytes of the (expanded) private key.
function RALMLDSAPrivateKeySize(AParam: TRALMLDSAParam): IntegerRAL;
/// Size in bytes of a signature.
function RALMLDSASignatureSize(AParam: TRALMLDSAParam): IntegerRAL;

{ ML-DSA.KeyGen_internal: AXi is the 32-byte seed; the private key is the
  expanded form of FIPS 204. }
procedure RALMLDSAKeyGenInternal(AParam: TRALMLDSAParam; const AXi: TBytes;
  out APublicKey, APrivateKey: TBytes);
{ ML-DSA.KeyGen with a random seed; ASeed is the 32 bytes to store as the private key. }
procedure RALMLDSAGenerateKeyPair(AParam: TRALMLDSAParam; out APublicKey,
  APrivateKey, ASeed: TBytes);

{ ML-DSA.Sign_internal over M' (the already framed message). ARnd is 32 bytes:
  zeros make the signature deterministic. }
function RALMLDSASignInternal(AParam: TRALMLDSAParam; const APrivateKey,
  AMPrime, ARnd: TBytes): TBytes;
/// The same from mu (the 64-byte message representative), for a message hashed outside.
function RALMLDSASignMu(AParam: TRALMLDSAParam; const APrivateKey, AMu,
  ARnd: TBytes): TBytes;
/// ML-DSA.Verify_internal over M'.
function RALMLDSAVerifyInternal(AParam: TRALMLDSAParam; const APublicKey,
  AMPrime, ASignature: TBytes): boolean;
/// The same from mu.
function RALMLDSAVerifyMu(AParam: TRALMLDSAParam; const APublicKey, AMu,
  ASignature: TBytes): boolean;

{ ML-DSA.Sign (pure, with a context of up to 255 bytes). Hedged (random) unless
  ADeterministic. }
function RALMLDSASign(AParam: TRALMLDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; ADeterministic: boolean = False): TBytes;
/// ML-DSA.Verify (pure).
function RALMLDSAVerify(AParam: TRALMLDSAParam; const APublicKey, AMessage,
  AContext, ASignature: TBytes): boolean;
/// HashML-DSA.Sign.
function RALMLDSASignHash(AParam: TRALMLDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; ADeterministic: boolean = False): TBytes;
/// HashML-DSA.Verify.
function RALMLDSAVerifyHash(AParam: TRALMLDSAParam; const APublicKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; const ASignature: TBytes): boolean;
/// M' of the pure interface: 0 || len(ctx) || ctx || M.
function RALMLDSAFrameMessage(const AMessage, AContext: TBytes): TBytes;
/// M' of HashML-DSA: 1 || len(ctx) || ctx || OID || PH(M).
function RALMLDSAFrameHashed(const AMessage, AContext: TBytes; AHash: TRALMLDSAPreHash): TBytes;

implementation

const
  Q = 8380417;
  QInv = 58728449; // q^-1 mod 2^32

type
  TPoly = array[0..255] of Integer;
  TPolyVec = array of TPoly;

  TDP = record
    K, L, Eta, Tau, Beta, Gamma1, Gamma2, Omega, CBytes: IntegerRAL;
    PkSize, SkSize, SigSize: IntegerRAL;
  end;

var
  GZetas: array[0..255] of Integer;
  GReady: boolean = False;

function GetP(AParam: TRALMLDSAParam): TDP;
begin
  case AParam of
    mldsa44:
      begin
        Result.K := 4; Result.L := 4; Result.Eta := 2; Result.Tau := 39;
        Result.Beta := 78; Result.Gamma1 := 1 shl 17; Result.Gamma2 := (Q - 1) div 88;
        Result.Omega := 80; Result.CBytes := 32;
      end;
    mldsa65:
      begin
        Result.K := 6; Result.L := 5; Result.Eta := 4; Result.Tau := 49;
        Result.Beta := 196; Result.Gamma1 := 1 shl 19; Result.Gamma2 := (Q - 1) div 32;
        Result.Omega := 55; Result.CBytes := 48;
      end;
  else
    begin
      Result.K := 8; Result.L := 7; Result.Eta := 2; Result.Tau := 60;
      Result.Beta := 120; Result.Gamma1 := 1 shl 19; Result.Gamma2 := (Q - 1) div 32;
      Result.Omega := 75; Result.CBytes := 64;
    end;
  end;
  Result.PkSize := 32 + 320 * Result.K;
  if Result.Eta = 2 then
    Result.SkSize := 128 + 96 * (Result.K + Result.L) + 416 * Result.K
  else
    Result.SkSize := 128 + 128 * (Result.K + Result.L) + 416 * Result.K;
  if Result.Gamma1 = (1 shl 17) then
    Result.SigSize := Result.CBytes + 576 * Result.L + Result.Omega + Result.K
  else
    Result.SigSize := Result.CBytes + 640 * Result.L + Result.Omega + Result.K;
end;

function RALMLDSAPublicKeySize(AParam: TRALMLDSAParam): IntegerRAL;
begin
  Result := GetP(AParam).PkSize;
end;

function RALMLDSAPrivateKeySize(AParam: TRALMLDSAParam): IntegerRAL;
begin
  Result := GetP(AParam).SkSize;
end;

function RALMLDSASignatureSize(AParam: TRALMLDSAParam): IntegerRAL;
begin
  Result := GetP(AParam).SigSize;
end;

{ arithmetic shift right by 31: 0 for a >= 0, -1 for a < 0 }
function Sar31(AValue: Integer): Integer; inline;
begin
  Result := -Integer(Cardinal(AValue) shr 31);
end;

function MontReduce(AValue: Int64RAL): Integer; inline;
var
  vT: Integer;
begin
  vT := Integer(AValue) * QInv;
  // AValue - vT*Q is a multiple of 2^32: the division is exact
  Result := Integer((AValue - Int64RAL(vT) * Q) div $100000000);
end;

function MontMul(A, B: Integer): Integer; inline;
begin
  Result := MontReduce(Int64RAL(A) * B);
end;

{ a mod q in (-6283009, 6283007] for a up to 2^31 - 2^22 }
function Reduce32(A: Integer): Integer; inline;
begin
  Result := A - ((A + (1 shl 22)) div (1 shl 23)) * Q;
end;

{ adds q to a negative value }
function CAddQ(A: Integer): Integer; inline;
begin
  Result := A + (Sar31(A) and Q);
end;

function BitRev8(AValue: IntegerRAL): IntegerRAL;
var
  I: IntegerRAL;
begin
  Result := 0;
  for I := 0 to 7 do
    if (AValue shr I) and 1 = 1 then
      Result := Result or (1 shl (7 - I));
end;

procedure Init;
var
  I, J: IntegerRAL;
  vZ, vP: Int64RAL;
begin
  if GReady then
    Exit;
  for I := 0 to 255 do
  begin
    vZ := 1;
    vP := 1753;
    J := BitRev8(I);
    while J > 0 do
    begin
      if J and 1 = 1 then
        vZ := (vZ * vP) mod Q;
      vP := (vP * vP) mod Q;
      J := J shr 1;
    end;
    // Montgomery form: times 2^32 mod q
    GZetas[I] := Integer((vZ * 4294967296) mod Q);
  end;
  GReady := True;
end;

procedure NTT(var A: TPoly);
var
  vK, vLen, vStart, J: IntegerRAL;
  vZ, vT: Integer;
begin
  vK := 0;
  vLen := 128;
  while vLen > 0 do
  begin
    vStart := 0;
    while vStart < 256 do
    begin
      Inc(vK);
      vZ := GZetas[vK];
      for J := vStart to vStart + vLen - 1 do
      begin
        vT := MontMul(vZ, A[J + vLen]);
        A[J + vLen] := A[J] - vT;
        A[J] := A[J] + vT;
      end;
      Inc(vStart, 2 * vLen);
    end;
    vLen := vLen shr 1;
  end;
end;

procedure InvNTT(var A: TPoly);
var
  vK, vLen, vStart, J: IntegerRAL;
  vZ, vT: Integer;
begin
  vK := 256;
  vLen := 1;
  while vLen < 256 do
  begin
    vStart := 0;
    while vStart < 256 do
    begin
      Dec(vK);
      vZ := -GZetas[vK];
      for J := vStart to vStart + vLen - 1 do
      begin
        vT := A[J];
        A[J] := vT + A[J + vLen];
        A[J + vLen] := vT - A[J + vLen];
        A[J + vLen] := MontMul(vZ, A[J + vLen]);
      end;
      Inc(vStart, 2 * vLen);
    end;
    vLen := vLen shl 1;
  end;
  // 2^64 / 256 mod q
  for J := 0 to 255 do
    A[J] := MontMul(41978, A[J]);
end;

procedure PointwiseMul(var C: TPoly; const A, B: TPoly);
var
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    C[I] := MontMul(A[I], B[I]);
end;

procedure PolyAdd(var A: TPoly; const B: TPoly);
var
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    A[I] := A[I] + B[I];
end;

procedure PolySub(var A: TPoly; const B: TPoly);
var
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    A[I] := A[I] - B[I];
end;

procedure PolyReduce(var A: TPoly);
var
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    A[I] := Reduce32(A[I]);
end;

procedure PolyCAddQ(var A: TPoly);
var
  I: IntegerRAL;
begin
  for I := 0 to 255 do
    A[I] := CAddQ(A[I]);
end;

{ true when some coefficient (reduced to its centered value) has |a| >= B }
function ChkNorm(const A: TPoly; AB: Integer): boolean;
var
  I: IntegerRAL;
  vT, vMask, vBad: Integer;
begin
  vBad := 0;
  for I := 0 to 255 do
  begin
    vT := Reduce32(A[I]);
    vMask := Sar31(vT);
    vT := (vT xor vMask) - vMask;
    // vBad gets the sign bit when AB - 1 - vT < 0
    vBad := vBad or Sar31(AB - 1 - vT);
  end;
  Result := vBad <> 0;
end;

procedure Wipe(var A: TBytes);
begin
  if Length(A) > 0 then
    FillChar(A[0], Length(A), 0);
end;

procedure WipeVec(var V: TPolyVec);
begin
  if Length(V) > 0 then
    FillChar(V[0], Length(V) * SizeOf(TPoly), 0);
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

function H(const AData: TBytes; ALen: IntegerRAL): TBytes;
begin
  Result := RALSHAKE256(AData, ALen);
end;

{ ---- rounding ---- }

procedure Power2Round(A: Integer; out A1, A0: Integer); inline;
begin
  A1 := (A + 4095) shr 13;
  A0 := A - (A1 shl 13);
end;

procedure Decompose(A: Integer; AGamma2: Integer; out A1, A0: Integer);
begin
  A1 := (A + 127) shr 7;
  if AGamma2 = (Q - 1) div 32 then
  begin
    A1 := (A1 * 1025 + (1 shl 21)) shr 22;
    A1 := A1 and 15;
  end
  else
  begin
    A1 := (A1 * 11275 + (1 shl 23)) shr 24;
    A1 := A1 xor (Sar31(43 - A1) and A1);
  end;
  A0 := A - A1 * 2 * AGamma2;
  A0 := A0 - (Sar31((Q - 1) div 2 - A0) and Q);
end;

function HighBitsOf(A, AGamma2: Integer): Integer;
var
  vA1, vA0: Integer;
begin
  Decompose(CAddQ(Reduce32(A)), AGamma2, vA1, vA0);
  Result := vA1;
end;

function LowBitsOf(A, AGamma2: Integer): Integer;
var
  vA1, vA0: Integer;
begin
  Decompose(CAddQ(Reduce32(A)), AGamma2, vA1, vA0);
  Result := vA0;
end;

function UseHint(A: Integer; AHint: Integer; AGamma2: Integer): Integer;
var
  vA1, vA0: Integer;
begin
  Decompose(A, AGamma2, vA1, vA0);
  if AHint = 0 then
  begin
    Result := vA1;
    Exit;
  end;
  if AGamma2 = (Q - 1) div 32 then
  begin
    if vA0 > 0 then
      Result := (vA1 + 1) and 15
    else
      Result := (vA1 - 1) and 15;
  end
  else
  begin
    if vA0 > 0 then
    begin
      if vA1 = 43 then Result := 0 else Result := vA1 + 1;
    end
    else
    begin
      if vA1 = 0 then Result := 43 else Result := vA1 - 1;
    end;
  end;
end;

{ ---- bit packing ---- }

{ packs 256 values of ABits bits each, little endian bit order }
procedure PackBits(const AVals: TPoly; ABits: IntegerRAL; var AOut: TBytes; AOffset: IntegerRAL);
var
  I, vNum: IntegerRAL;
  vAcc: UInt64RAL;
begin
  vAcc := 0;
  vNum := 0;
  for I := 0 to 255 do
  begin
    vAcc := vAcc or (UInt64RAL(Cardinal(AVals[I])) shl vNum);
    Inc(vNum, ABits);
    while vNum >= 8 do
    begin
      AOut[AOffset] := Byte(vAcc);
      Inc(AOffset);
      vAcc := vAcc shr 8;
      Dec(vNum, 8);
    end;
  end;
end;

procedure UnpackBits(const AIn: TBytes; AOffset, ABits: IntegerRAL; var AVals: TPoly);
var
  I, vNum: IntegerRAL;
  vAcc, vMask: UInt64RAL;
begin
  vAcc := 0;
  vNum := 0;
  vMask := (UInt64RAL(1) shl ABits) - 1;
  for I := 0 to 255 do
  begin
    while vNum < ABits do
    begin
      vAcc := vAcc or (UInt64RAL(AIn[AOffset]) shl vNum);
      Inc(AOffset);
      Inc(vNum, 8);
    end;
    AVals[I] := Integer(vAcc and vMask);
    vAcc := vAcc shr ABits;
    Dec(vNum, ABits);
  end;
end;

{ ---- sampling ---- }

{ RejNTTPoly (algorithm 30) }
procedure RejNTTPoly(const ARho: TBytes; ACol, ARow: Byte; var A: TPoly);
var
  vX: TRALSHAKE;
  vIn: TBytes;
  vB: array[0..2] of Byte;
  I: IntegerRAL;
  vV: Integer;
begin
  SetLength(vIn, 34);
  Move(ARho[0], vIn[0], 32);
  vIn[32] := ACol;
  vIn[33] := ARow;
  vX := TRALSHAKE.Create(128);
  try
    vX.Absorb(vIn);
    I := 0;
    while I < 256 do
    begin
      vX.Squeeze(@vB[0], 3);
      vV := vB[0] + 256 * vB[1] + 65536 * (vB[2] and $7F);
      if vV < Q then
      begin
        A[I] := vV;
        Inc(I);
      end;
    end;
  finally
    vX.Free;
  end;
end;

{ RejBoundedPoly (algorithm 31) }
procedure RejBoundedPoly(const ARho: TBytes; AIdx: IntegerRAL; AEta: IntegerRAL; var A: TPoly);
var
  vX: TRALSHAKE;
  vIn: TBytes;
  vB: Byte;
  I: IntegerRAL;
  vZ0, vZ1: IntegerRAL;
begin
  SetLength(vIn, 66);
  Move(ARho[0], vIn[0], 64);
  vIn[64] := Byte(AIdx);
  vIn[65] := Byte(AIdx shr 8);
  vX := TRALSHAKE.Create(256);
  try
    vX.Absorb(vIn);
    I := 0;
    while I < 256 do
    begin
      vX.Squeeze(@vB, 1);
      vZ0 := vB and 15;
      vZ1 := vB shr 4;
      if AEta = 2 then
      begin
        if vZ0 < 15 then
        begin
          A[I] := 2 - (vZ0 mod 5);
          Inc(I);
        end;
        if (vZ1 < 15) and (I < 256) then
        begin
          A[I] := 2 - (vZ1 mod 5);
          Inc(I);
        end;
      end
      else
      begin
        if vZ0 < 9 then
        begin
          A[I] := 4 - vZ0;
          Inc(I);
        end;
        if (vZ1 < 9) and (I < 256) then
        begin
          A[I] := 4 - vZ1;
          Inc(I);
        end;
      end;
    end;
  finally
    vX.Free;
  end;
  Wipe(vIn);
end;

procedure ExpandA(const AP: TDP; const ARho: TBytes; var AMat: TPolyVec);
var
  R, S: IntegerRAL;
begin
  SetLength(AMat, AP.K * AP.L);
  for R := 0 to AP.K - 1 do
    for S := 0 to AP.L - 1 do
      RejNTTPoly(ARho, S, R, AMat[R * AP.L + S]);
end;

{ SampleInBall (algorithm 29) }
procedure SampleInBall(const AP: TDP; const ASeed: TBytes; var C: TPoly);
var
  vX: TRALSHAKE;
  vS: array[0..7] of Byte;
  vB: Byte;
  I, J: IntegerRAL;
  vSigns: UInt64RAL;
begin
  vX := TRALSHAKE.Create(256);
  try
    vX.Absorb(ASeed);
    vX.Squeeze(@vS[0], 8);
    vSigns := 0;
    for I := 7 downto 0 do
      vSigns := (vSigns shl 8) or vS[I];
    FillChar(C, SizeOf(C), 0);
    for I := 256 - AP.Tau to 255 do
    begin
      repeat
        vX.Squeeze(@vB, 1);
        J := vB;
      until J <= I;
      C[I] := C[J];
      C[J] := 1 - 2 * Integer(vSigns and 1);
      vSigns := vSigns shr 1;
    end;
  finally
    vX.Free;
  end;
end;

procedure ExpandMask(const AP: TDP; const ARho: TBytes; AKappa: IntegerRAL; var AY: TPolyVec);
var
  R, vC, I: IntegerRAL;
  vIn, vV: TBytes;
  vBits: IntegerRAL;
  vT: TPoly;
begin
  if AP.Gamma1 = (1 shl 17) then vBits := 18 else vBits := 20;
  SetLength(AY, AP.L);
  SetLength(vIn, 66);
  Move(ARho[0], vIn[0], 64);
  for R := 0 to AP.L - 1 do
  begin
    vC := AKappa + R;
    vIn[64] := Byte(vC);
    vIn[65] := Byte(vC shr 8);
    vV := H(vIn, 32 * vBits);
    UnpackBits(vV, 0, vBits, vT);
    for I := 0 to 255 do
      AY[R][I] := AP.Gamma1 - vT[I];
  end;
  Wipe(vV);
end;

{ ---- key and signature encodings ---- }

procedure PackHint(const AP: TDP; const AH: TPolyVec; var AOut: TBytes; AOffset: IntegerRAL);
var
  I, J, vIdx: IntegerRAL;
begin
  FillChar(AOut[AOffset], AP.Omega + AP.K, 0);
  vIdx := 0;
  for I := 0 to AP.K - 1 do
  begin
    for J := 0 to 255 do
      if AH[I][J] <> 0 then
      begin
        AOut[AOffset + vIdx] := J;
        Inc(vIdx);
      end;
    AOut[AOffset + AP.Omega + I] := vIdx;
  end;
end;

{ HintBitUnpack (algorithm 21); false for a malformed hint }
function UnpackHint(const AP: TDP; const AIn: TBytes; AOffset: IntegerRAL; var AH: TPolyVec): boolean;
var
  I, J, vIdx, vEnd: IntegerRAL;
begin
  Result := False;
  SetLength(AH, AP.K);
  FillChar(AH[0], AP.K * SizeOf(TPoly), 0);
  vIdx := 0;
  for I := 0 to AP.K - 1 do
  begin
    vEnd := AIn[AOffset + AP.Omega + I];
    if (vEnd < vIdx) or (vEnd > AP.Omega) then
      Exit;
    J := vIdx;
    while J < vEnd do
    begin
      if (J > vIdx) and (AIn[AOffset + J] <= AIn[AOffset + J - 1]) then
        Exit;
      AH[I][AIn[AOffset + J]] := 1;
      Inc(J);
    end;
    vIdx := vEnd;
  end;
  for J := vIdx to AP.Omega - 1 do
    if AIn[AOffset + J] <> 0 then
      Exit;
  Result := True;
end;

function W1Bits(const AP: TDP): IntegerRAL;
begin
  if AP.Gamma2 = (Q - 1) div 32 then Result := 4 else Result := 6;
end;

function W1Encode(const AP: TDP; const AW1: TPolyVec): TBytes;
var
  I, vBits, vSize: IntegerRAL;
begin
  Result := nil;
  vBits := W1Bits(AP);
  vSize := 32 * vBits;
  SetLength(Result, AP.K * vSize);
  for I := 0 to AP.K - 1 do
    PackBits(AW1[I], vBits, Result, I * vSize);
end;

function EtaBits(const AP: TDP): IntegerRAL;
begin
  if AP.Eta = 2 then Result := 3 else Result := 4;
end;

procedure EncodeSecretPoly(const AP: TDP; const A: TPoly; var AOut: TBytes; AOffset: IntegerRAL);
var
  I: IntegerRAL;
  vT: TPoly;
begin
  for I := 0 to 255 do
    vT[I] := AP.Eta - A[I];
  PackBits(vT, EtaBits(AP), AOut, AOffset);
end;

procedure DecodeSecretPoly(const AP: TDP; const AIn: TBytes; AOffset: IntegerRAL; var A: TPoly);
var
  I: IntegerRAL;
begin
  UnpackBits(AIn, AOffset, EtaBits(AP), A);
  for I := 0 to 255 do
    A[I] := AP.Eta - A[I];
end;

{ ---- key generation ---- }

procedure RALMLDSAKeyGenInternal(AParam: TRALMLDSAParam; const AXi: TBytes;
  out APublicKey, APrivateKey: TBytes);
var
  vP: TDP;
  vIn, vExp, vRho, vRhoP, vKey, vTr: TBytes;
  vA, vS1, vS2, vT1, vT0: TPolyVec;
  vS1Hat: TPolyVec;
  vTmp, vAcc: TPoly;
  I, J, vOff: IntegerRAL;
  vA1, vA0: Integer;
begin
  Init;
  if Length(AXi) <> 32 then
    raise ERALException.Create('ML-DSA needs a 32-byte seed');
  vP := GetP(AParam);
  SetLength(vIn, 34);
  Move(AXi[0], vIn[0], 32);
  vIn[32] := vP.K;
  vIn[33] := vP.L;
  vExp := H(vIn, 128);
  vRho := Copy(vExp, 0, 32);
  vRhoP := Copy(vExp, 32, 64);
  vKey := Copy(vExp, 96, 32);
  ExpandA(vP, vRho, vA);
  SetLength(vS1, vP.L);
  SetLength(vS2, vP.K);
  for I := 0 to vP.L - 1 do
    RejBoundedPoly(vRhoP, I, vP.Eta, vS1[I]);
  for I := 0 to vP.K - 1 do
    RejBoundedPoly(vRhoP, vP.L + I, vP.Eta, vS2[I]);
  SetLength(vS1Hat, vP.L);
  for I := 0 to vP.L - 1 do
  begin
    vS1Hat[I] := vS1[I];
    NTT(vS1Hat[I]);
  end;
  SetLength(vT1, vP.K);
  SetLength(vT0, vP.K);
  for I := 0 to vP.K - 1 do
  begin
    FillChar(vAcc, SizeOf(vAcc), 0);
    for J := 0 to vP.L - 1 do
    begin
      PointwiseMul(vTmp, vA[I * vP.L + J], vS1Hat[J]);
      PolyAdd(vAcc, vTmp);
    end;
    PolyReduce(vAcc);
    InvNTT(vAcc);
    PolyAdd(vAcc, vS2[I]);
    PolyReduce(vAcc);
    PolyCAddQ(vAcc);
    for J := 0 to 255 do
    begin
      Power2Round(vAcc[J], vA1, vA0);
      vT1[I][J] := vA1;
      vT0[I][J] := vA0;
    end;
  end;
  SetLength(APublicKey, vP.PkSize);
  Move(vRho[0], APublicKey[0], 32);
  for I := 0 to vP.K - 1 do
    PackBits(vT1[I], 10, APublicKey, 32 + 320 * I);
  vTr := H(APublicKey, 64);
  SetLength(APrivateKey, vP.SkSize);
  Move(vRho[0], APrivateKey[0], 32);
  Move(vKey[0], APrivateKey[32], 32);
  Move(vTr[0], APrivateKey[64], 64);
  vOff := 128;
  for I := 0 to vP.L - 1 do
  begin
    EncodeSecretPoly(vP, vS1[I], APrivateKey, vOff);
    Inc(vOff, 32 * EtaBits(vP));
  end;
  for I := 0 to vP.K - 1 do
  begin
    EncodeSecretPoly(vP, vS2[I], APrivateKey, vOff);
    Inc(vOff, 32 * EtaBits(vP));
  end;
  for I := 0 to vP.K - 1 do
  begin
    for J := 0 to 255 do
      vTmp[J] := (1 shl 12) - vT0[I][J];
    PackBits(vTmp, 13, APrivateKey, vOff);
    Inc(vOff, 416);
  end;
  Wipe(vIn);
  Wipe(vExp);
  Wipe(vRhoP);
  Wipe(vKey);
  WipeVec(vS1);
  WipeVec(vS2);
  WipeVec(vS1Hat);
  WipeVec(vT0);
  FillChar(vAcc, SizeOf(vAcc), 0);
  FillChar(vTmp, SizeOf(vTmp), 0);
end;

procedure RALMLDSAGenerateKeyPair(AParam: TRALMLDSAParam; out APublicKey,
  APrivateKey, ASeed: TBytes);
begin
  ASeed := RandomBytes(32);
  RALMLDSAKeyGenInternal(AParam, ASeed, APublicKey, APrivateKey);
end;

{ ---- signing ---- }

function MuOf(const ATr, AMPrime: TBytes): TBytes;
begin
  Result := H(Cat(ATr, AMPrime), 64);
end;

function SignFromMu(const AP: TDP; const ASk, AMu, ARnd: TBytes): TBytes;
var
  vRho, vKey, vRhoPP, vCT, vW1Enc, vIn: TBytes;
  vS1, vS2, vT0, vA, vY, vYHat, vW, vW1, vZ, vCS2, vR0, vH, vCT0: TPolyVec;
  vS1Hat, vS2Hat, vT0Hat: TPolyVec;
  vC, vCHat, vTmp, vAcc: TPoly;
  vOff, I, J, K, vKappa, vCount: IntegerRAL;
  vA1, vA0: Integer;
  vBad: boolean;
begin
  Result := nil;
  vRho := Copy(ASk, 0, 32);
  vKey := Copy(ASk, 32, 32);
  SetLength(vS1, AP.L);
  SetLength(vS2, AP.K);
  SetLength(vT0, AP.K);
  vOff := 128;
  for I := 0 to AP.L - 1 do
  begin
    DecodeSecretPoly(AP, ASk, vOff, vS1[I]);
    Inc(vOff, 32 * EtaBits(AP));
  end;
  for I := 0 to AP.K - 1 do
  begin
    DecodeSecretPoly(AP, ASk, vOff, vS2[I]);
    Inc(vOff, 32 * EtaBits(AP));
  end;
  for I := 0 to AP.K - 1 do
  begin
    UnpackBits(ASk, vOff, 13, vT0[I]);
    for J := 0 to 255 do
      vT0[I][J] := (1 shl 12) - vT0[I][J];
    Inc(vOff, 416);
  end;
  vS1Hat := Copy(vS1, 0, AP.L);
  vS2Hat := Copy(vS2, 0, AP.K);
  vT0Hat := Copy(vT0, 0, AP.K);
  for I := 0 to AP.L - 1 do NTT(vS1Hat[I]);
  for I := 0 to AP.K - 1 do NTT(vS2Hat[I]);
  for I := 0 to AP.K - 1 do NTT(vT0Hat[I]);
  ExpandA(AP, vRho, vA);

  SetLength(vIn, 32 + 32 + 64);
  Move(vKey[0], vIn[0], 32);
  Move(ARnd[0], vIn[32], 32);
  Move(AMu[0], vIn[64], 64);
  vRhoPP := H(vIn, 64);

  SetLength(vYHat, AP.L);
  SetLength(vW, AP.K);
  SetLength(vW1, AP.K);
  SetLength(vZ, AP.L);
  SetLength(vCS2, AP.K);
  SetLength(vR0, AP.K);
  SetLength(vCT0, AP.K);
  SetLength(vH, AP.K);
  vKappa := 0;
  repeat
    ExpandMask(AP, vRhoPP, vKappa, vY);
    Inc(vKappa, AP.L);
    for I := 0 to AP.L - 1 do
    begin
      vYHat[I] := vY[I];
      NTT(vYHat[I]);
    end;
    for I := 0 to AP.K - 1 do
    begin
      FillChar(vAcc, SizeOf(vAcc), 0);
      for J := 0 to AP.L - 1 do
      begin
        PointwiseMul(vTmp, vA[I * AP.L + J], vYHat[J]);
        PolyAdd(vAcc, vTmp);
      end;
      PolyReduce(vAcc);
      InvNTT(vAcc);
      PolyReduce(vAcc);
      PolyCAddQ(vAcc);
      vW[I] := vAcc;
      for J := 0 to 255 do
      begin
        Decompose(vAcc[J], AP.Gamma2, vA1, vA0);
        vW1[I][J] := vA1;
      end;
    end;
    vW1Enc := W1Encode(AP, vW1);
    vCT := H(Cat(AMu, vW1Enc), AP.CBytes);
    SampleInBall(AP, vCT, vC);
    vCHat := vC;
    NTT(vCHat);
    vBad := False;
    // z = y + c s1, checked against gamma1 - beta
    for I := 0 to AP.L - 1 do
    begin
      PointwiseMul(vTmp, vCHat, vS1Hat[I]);
      InvNTT(vTmp);
      vZ[I] := vY[I];
      PolyAdd(vZ[I], vTmp);
      PolyReduce(vZ[I]);
      if ChkNorm(vZ[I], AP.Gamma1 - AP.Beta) then
        vBad := True;
    end;
    // r0 = LowBits(w - c s2)
    for I := 0 to AP.K - 1 do
    begin
      PointwiseMul(vTmp, vCHat, vS2Hat[I]);
      InvNTT(vTmp);
      PolyReduce(vTmp);
      vCS2[I] := vTmp;
      vAcc := vW[I];
      PolySub(vAcc, vTmp);
      PolyReduce(vAcc);
      PolyCAddQ(vAcc);
      for J := 0 to 255 do
      begin
        Decompose(vAcc[J], AP.Gamma2, vA1, vA0);
        vR0[I][J] := vA0;
      end;
      if ChkNorm(vR0[I], AP.Gamma2 - AP.Beta) then
        vBad := True;
    end;
    if not vBad then
    begin
      vCount := 0;
      for I := 0 to AP.K - 1 do
      begin
        PointwiseMul(vTmp, vCHat, vT0Hat[I]);
        InvNTT(vTmp);
        PolyReduce(vTmp);
        vCT0[I] := vTmp;
        if ChkNorm(vTmp, AP.Gamma2) then
          vBad := True;
        // h = MakeHint(-ct0, w - cs2 + ct0)
        for J := 0 to 255 do
        begin
          K := HighBitsOf(vW[I][J] - vCS2[I][J] + vCT0[I][J], AP.Gamma2);
          vA1 := HighBitsOf(vW[I][J] - vCS2[I][J], AP.Gamma2);
          if K <> vA1 then
          begin
            vH[I][J] := 1;
            Inc(vCount);
          end
          else
            vH[I][J] := 0;
        end;
      end;
      if vCount > AP.Omega then
        vBad := True;
    end;
  until not vBad;

  SetLength(Result, AP.SigSize);
  Move(vCT[0], Result[0], AP.CBytes);
  vOff := AP.CBytes;
  for I := 0 to AP.L - 1 do
  begin
    for J := 0 to 255 do
      vTmp[J] := AP.Gamma1 - vZ[I][J];
    if AP.Gamma1 = (1 shl 17) then
    begin
      PackBits(vTmp, 18, Result, vOff);
      Inc(vOff, 576);
    end
    else
    begin
      PackBits(vTmp, 20, Result, vOff);
      Inc(vOff, 640);
    end;
  end;
  PackHint(AP, vH, Result, vOff);

  Wipe(vKey);
  Wipe(vRhoPP);
  Wipe(vIn);
  WipeVec(vS1);
  WipeVec(vS2);
  WipeVec(vT0);
  WipeVec(vS1Hat);
  WipeVec(vS2Hat);
  WipeVec(vT0Hat);
  WipeVec(vY);
  WipeVec(vYHat);
  WipeVec(vCS2);
  WipeVec(vCT0);
  FillChar(vCHat, SizeOf(vCHat), 0);
  FillChar(vTmp, SizeOf(vTmp), 0);
  FillChar(vAcc, SizeOf(vAcc), 0);
end;

function RALMLDSASignMu(AParam: TRALMLDSAParam; const APrivateKey, AMu,
  ARnd: TBytes): TBytes;
var
  vP: TDP;
begin
  Init;
  vP := GetP(AParam);
  if (Length(APrivateKey) <> vP.SkSize) or (Length(AMu) <> 64) or (Length(ARnd) <> 32) then
    raise ERALException.Create('ML-DSA: wrong size of the private key, mu or randomness');
  Result := SignFromMu(vP, APrivateKey, AMu, ARnd);
end;

function RALMLDSASignInternal(AParam: TRALMLDSAParam; const APrivateKey,
  AMPrime, ARnd: TBytes): TBytes;
var
  vP: TDP;
  vMu: TBytes;
begin
  Init;
  vP := GetP(AParam);
  if Length(APrivateKey) <> vP.SkSize then
    raise ERALException.Create('ML-DSA: wrong size of the private key');
  vMu := MuOf(Copy(APrivateKey, 64, 64), AMPrime);
  Result := RALMLDSASignMu(AParam, APrivateKey, vMu, ARnd);
end;

{ ---- verification ---- }

function VerifyFromMu(const AP: TDP; const APk, AMu, ASig: TBytes): boolean;
var
  vRho, vCT, vW1Enc, vCT2: TBytes;
  vT1, vA, vZ, vH, vW1: TPolyVec;
  vC, vCHat, vTmp, vAcc: TPoly;
  I, J, vOff: IntegerRAL;
  vBits: IntegerRAL;
  vBad: Integer;
begin
  Result := False;
  vRho := Copy(APk, 0, 32);
  SetLength(vT1, AP.K);
  for I := 0 to AP.K - 1 do
    UnpackBits(APk, 32 + 320 * I, 10, vT1[I]);
  vCT := Copy(ASig, 0, AP.CBytes);
  SetLength(vZ, AP.L);
  vOff := AP.CBytes;
  if AP.Gamma1 = (1 shl 17) then vBits := 18 else vBits := 20;
  for I := 0 to AP.L - 1 do
  begin
    UnpackBits(ASig, vOff, vBits, vZ[I]);
    for J := 0 to 255 do
      vZ[I][J] := AP.Gamma1 - vZ[I][J];
    Inc(vOff, 32 * vBits);
  end;
  if not UnpackHint(AP, ASig, vOff, vH) then
    Exit;
  vBad := 0;
  for I := 0 to AP.L - 1 do
    if ChkNorm(vZ[I], AP.Gamma1 - AP.Beta) then
      vBad := 1;
  if vBad <> 0 then
    Exit;
  ExpandA(AP, vRho, vA);
  SampleInBall(AP, vCT, vC);
  vCHat := vC;
  NTT(vCHat);
  for I := 0 to AP.L - 1 do
    NTT(vZ[I]);
  SetLength(vW1, AP.K);
  for I := 0 to AP.K - 1 do
  begin
    FillChar(vAcc, SizeOf(vAcc), 0);
    for J := 0 to AP.L - 1 do
    begin
      PointwiseMul(vTmp, vA[I * AP.L + J], vZ[J]);
      PolyAdd(vAcc, vTmp);
    end;
    // t1 * 2^d
    for J := 0 to 255 do
      vTmp[J] := vT1[I][J] shl 13;
    NTT(vTmp);
    PointwiseMul(vTmp, vCHat, vTmp);
    PolySub(vAcc, vTmp);
    PolyReduce(vAcc);
    InvNTT(vAcc);
    PolyReduce(vAcc);
    PolyCAddQ(vAcc);
    for J := 0 to 255 do
      vW1[I][J] := UseHint(vAcc[J], vH[I][J], AP.Gamma2);
  end;
  vW1Enc := W1Encode(AP, vW1);
  vCT2 := H(Cat(AMu, vW1Enc), AP.CBytes);
  vBad := 0;
  for I := 0 to AP.CBytes - 1 do
    vBad := vBad or (vCT[I] xor vCT2[I]);
  Result := vBad = 0;
end;

function RALMLDSAVerifyMu(AParam: TRALMLDSAParam; const APublicKey, AMu,
  ASignature: TBytes): boolean;
var
  vP: TDP;
begin
  Init;
  vP := GetP(AParam);
  Result := (Length(APublicKey) = vP.PkSize) and (Length(ASignature) = vP.SigSize)
    and (Length(AMu) = 64) and VerifyFromMu(vP, APublicKey, AMu, ASignature);
end;

function RALMLDSAVerifyInternal(AParam: TRALMLDSAParam; const APublicKey,
  AMPrime, ASignature: TBytes): boolean;
var
  vP: TDP;
begin
  Init;
  vP := GetP(AParam);
  Result := (Length(APublicKey) = vP.PkSize) and (Length(ASignature) = vP.SigSize);
  if Result then
    Result := VerifyFromMu(vP, APublicKey, MuOf(H(APublicKey, 64), AMPrime), ASignature);
end;

{ ---- the pure and the hashed interfaces ---- }

function RALMLDSAFrameMessage(const AMessage, AContext: TBytes): TBytes;
var
  vHead: TBytes;
begin
  if Length(AContext) > 255 then
    raise ERALException.Create('ML-DSA: the context is longer than 255 bytes');
  SetLength(vHead, 2);
  vHead[0] := 0;
  vHead[1] := Length(AContext);
  Result := Cat(Cat(vHead, AContext), AMessage);
end;

function PreHashOID(AHash: TRALMLDSAPreHash): TBytes;
const
  // the last byte of 2.16.840.1.101.3.4.2.x
  Last: array[TRALMLDSAPreHash] of Byte = (4, 1, 2, 3, 5, 6, 7, 8, 9, 10, 11, 12);
begin
  Result := nil;
  SetLength(Result, 11);
  Result[0] := $06; Result[1] := $09; Result[2] := $60; Result[3] := $86;
  Result[4] := $48; Result[5] := $01; Result[6] := $65; Result[7] := $03;
  Result[8] := $04; Result[9] := $02;
  Result[10] := Last[AHash];
end;

function DigestOf(AHash: TRALMLDSAPreHash; const AData: TBytes): TBytes;
var
  vH32: TRALSHA2_32;
  vH64: TRALSHA2_64;
begin
  case AHash of
    mdhSHA224, mdhSHA256:
      begin
        vH32 := TRALSHA2_32.Create;
        try
          if AHash = mdhSHA224 then vH32.Version := rsv224 else vH32.Version := rsv256;
          vH32.HashBegin;
          if Length(AData) > 0 then vH32.HashUpdate(@AData[0], Length(AData));
          Result := vH32.HashEnd;
        finally
          vH32.Free;
        end;
      end;
    mdhSHA384, mdhSHA512, mdhSHA512_224, mdhSHA512_256:
      begin
        vH64 := TRALSHA2_64.Create;
        try
          case AHash of
            mdhSHA384: vH64.Version := rsv384;
            mdhSHA512: vH64.Version := rsv512;
            mdhSHA512_224: vH64.Version := rsv512_224;
          else
            vH64.Version := rsv512_256;
          end;
          vH64.HashBegin;
          if Length(AData) > 0 then vH64.HashUpdate(@AData[0], Length(AData));
          Result := vH64.HashEnd;
        finally
          vH64.Free;
        end;
      end;
    mdhSHA3_224: Result := RALSHA3_224(AData);
    mdhSHA3_256: Result := RALSHA3_256(AData);
    mdhSHA3_384: Result := RALSHA3_384(AData);
    mdhSHA3_512: Result := RALSHA3_512(AData);
    mdhSHAKE128: Result := RALSHAKE128(AData, 32);
  else
    Result := RALSHAKE256(AData, 64);
  end;
end;

function RALMLDSAFrameHashed(const AMessage, AContext: TBytes; AHash: TRALMLDSAPreHash): TBytes;
var
  vHead: TBytes;
begin
  if Length(AContext) > 255 then
    raise ERALException.Create('ML-DSA: the context is longer than 255 bytes');
  SetLength(vHead, 2);
  vHead[0] := 1;
  vHead[1] := Length(AContext);
  Result := Cat(Cat(Cat(vHead, AContext), PreHashOID(AHash)), DigestOf(AHash, AMessage));
end;

function RndFor(ADeterministic: boolean): TBytes;
begin
  Result := nil;
  if ADeterministic then
  begin
    SetLength(Result, 32);
    FillChar(Result[0], 32, 0);
  end
  else
    Result := RandomBytes(32);
end;

function RALMLDSASign(AParam: TRALMLDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; ADeterministic: boolean): TBytes;
begin
  Result := RALMLDSASignInternal(AParam, APrivateKey,
    RALMLDSAFrameMessage(AMessage, AContext), RndFor(ADeterministic));
end;

function RALMLDSAVerify(AParam: TRALMLDSAParam; const APublicKey, AMessage,
  AContext, ASignature: TBytes): boolean;
begin
  Result := (Length(AContext) <= 255) and RALMLDSAVerifyInternal(AParam, APublicKey,
    RALMLDSAFrameMessage(AMessage, AContext), ASignature);
end;

function RALMLDSASignHash(AParam: TRALMLDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; ADeterministic: boolean): TBytes;
begin
  Result := RALMLDSASignInternal(AParam, APrivateKey,
    RALMLDSAFrameHashed(AMessage, AContext, AHash), RndFor(ADeterministic));
end;

function RALMLDSAVerifyHash(AParam: TRALMLDSAParam; const APublicKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; const ASignature: TBytes): boolean;
begin
  Result := (Length(AContext) <= 255) and RALMLDSAVerifyInternal(AParam, APublicKey,
    RALMLDSAFrameHashed(AMessage, AContext, AHash), ASignature);
end;

end.
