/// Ed448 (RFC 8032 section 5.2), pure Pascal, no library: the signing path takes no
/// branch and indexes no table by a secret value.
unit RALEd448;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{ the scalar arithmetic wraps on masks and carries by design }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALTools, RALSHA3, RALCurve448;

{ The 57-byte public key of a 57-byte seed (the private key). }
function RALEd448PublicKey(const ASeed: TBytes): TBytes;
{ The 114-byte signature of AMessage by ASeed (57 bytes). AContext (at most 255
  bytes, normally empty) separates the uses of one key. }
function RALEd448Sign(const AMessage, ASeed, AContext: TBytes): TBytes;
{ True when ASignature (114 bytes) is a valid signature of AMessage by APublicKey
  (57 bytes) with AContext; S >= L and points that are not on the curve are refused. }
function RALEd448Verify(const AMessage, ASignature, APublicKey, AContext: TBytes): boolean;
{ A key pair from 57 random bytes: the seed (private key) and its public key. }
procedure RALEd448GenerateKeyPair(out ASeed, APublic: TBytes);

implementation

type
  { A point of the curve in projective coordinates (X, Y, Z). }
  TRALEd448Point = array[0..2] of TRALGF448;
  { A big number of 32-bit limbs, little-endian. }
  TRALWords = array[0..31] of Cardinal;

const
  cBaseX: TRALGF448 = ($70cc05e, $26a82bc, $0938e26, $80e18b0, $511433b, $f72ab66,
    $412ae1a, $a3d3a46, $a6de324, $0f1767e, $4657047, $36da9e1, $5a622bf,
    $ed221d1, $66bed0d, $4f1970c);
  cBaseY: TRALGF448 = ($230fa14, $08795bf, $7c8ad98, $132c4ed, $9c4fdbd, $1ce67c3,
    $73ad3ff, $05a0c2d, $7789c1e, $a398408, $a73736c, $c7624be, $03756c9,
    $2488762, $16eb6bc, $693f467);
  { The group order L = 2^446 - cLowC, with cLowC of seven words, and L itself. }
  cLowC: array[0..6] of Cardinal = ($54a7bb0d, $dc873d6d, $723a70aa, $de933d8d,
    $5129c96f, $3bb124b6, $8335dc16);
  cL: array[0..13] of Cardinal = ($ab5844f3, $2378c292, $8dc58f55, $216cc272,
    $aed63690, $c44edb49, $7cca23e9, $ffffffff, $ffffffff, $ffffffff, $ffffffff,
    $ffffffff, $ffffffff, $3fffffff);
  cDomPrefix: array[0..7] of Byte = (Ord('S'), Ord('i'), Ord('g'), Ord('E'),
    Ord('d'), Ord('4'), Ord('4'), Ord('8'));

{ ---------------------------------------------------------------- scalars }

procedure WordsFromBytes(var AOut: TRALWords; const ABytes: TBytes);
var
  i: IntegerRAL;
begin
  FillChar(AOut, SizeOf(AOut), 0);
  for i := 0 to Length(ABytes) - 1 do
    AOut[i shr 2] := AOut[i shr 2] or (Cardinal(ABytes[i]) shl (8 * (i and 3)));
end;

function WordsToBytes(const AValue: TRALWords; ALen: IntegerRAL): TBytes;
var
  i: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, ALen);
  for i := 0 to ALen - 1 do
    Result[i] := Byte((AValue[i shr 2] shr (8 * (i and 3))) and $FF);
end;

{ AValue := (AValue mod 2^446) + (AValue shr 446) * cLowC, which is congruent mod L. }
procedure FoldOnce(var AValue: TRALWords);
var
  vHi: array[0..18] of Cardinal;
  vT: TRALWords;
  i, j: IntegerRAL;
  vCarry, vProd: UInt64RAL;
begin
  for j := 0 to 17 do
    vHi[j] := (AValue[13 + j] shr 30) or (Cardinal(AValue[14 + j] shl 2));
  vHi[18] := AValue[31] shr 30;
  AValue[13] := AValue[13] and $3FFFFFFF;
  for i := 14 to 31 do
    AValue[i] := 0;
  FillChar(vT, SizeOf(vT), 0);
  for i := 0 to 18 do
  begin
    vCarry := 0;
    for j := 0 to 6 do
    begin
      vProd := UInt64RAL(vHi[i]) * cLowC[j] + vT[i + j] + vCarry;
      vT[i + j] := Cardinal(vProd and $FFFFFFFF);
      vCarry := vProd shr 32;
    end;
    j := i + 7;
    while (vCarry <> 0) and (j < 32) do
    begin
      vProd := UInt64RAL(vT[j]) + vCarry;
      vT[j] := Cardinal(vProd and $FFFFFFFF);
      vCarry := vProd shr 32;
      Inc(j);
    end;
  end;
  vCarry := 0;
  for i := 0 to 31 do
  begin
    vProd := UInt64RAL(AValue[i]) + vT[i] + vCarry;
    AValue[i] := Cardinal(vProd and $FFFFFFFF);
    vCarry := vProd shr 32;
  end;
end;

procedure SubtractL(var AValue: TRALWords);
var
  vT: TRALWords;
  i: IntegerRAL;
  vBorrow, vDiff, vMask: UInt64RAL;
  vL: UInt64RAL;
begin
  vBorrow := 0;
  for i := 0 to 31 do
  begin
    if i <= 13 then
      vL := cL[i]
    else
      vL := 0;
    vDiff := UInt64RAL(AValue[i]) - vL - vBorrow;
    vT[i] := Cardinal(vDiff and $FFFFFFFF);
    vBorrow := (vDiff shr 63) and 1;
  end;
  { keep the difference only when there was no borrow }
  vMask := UInt64RAL(0) - (1 - vBorrow);
  for i := 0 to 31 do
    AValue[i] := AValue[i] xor (Cardinal(vMask and $FFFFFFFF) and (AValue[i] xor vT[i]));
end;

procedure ReduceL(var AValue: TRALWords);
var
  i: IntegerRAL;
begin
  for i := 1 to 5 do
    FoldOnce(AValue);
  SubtractL(AValue);
  SubtractL(AValue);
end;

{ The number in ABytes (little-endian, up to 114 bytes) modulo L, as 57 bytes. }
function ScalarFromBytes(const ABytes: TBytes): TBytes;
var
  vW: TRALWords;
begin
  WordsFromBytes(vW, ABytes);
  ReduceL(vW);
  Result := WordsToBytes(vW, 57);
  FillChar(vW, SizeOf(vW), 0);
end;

{ (A + B * C) mod L as 57 bytes; A, B and C hold less than 2^447. }
function ScalarMulAdd(const A, B, C: TBytes): TBytes;
var
  vA, vB, vC, vP: TRALWords;
  i, j: IntegerRAL;
  vCarry, vProd: UInt64RAL;
begin
  WordsFromBytes(vA, A);
  WordsFromBytes(vB, B);
  WordsFromBytes(vC, C);
  FillChar(vP, SizeOf(vP), 0);
  for i := 0 to 14 do
  begin
    vCarry := 0;
    for j := 0 to 14 do
    begin
      vProd := UInt64RAL(vB[i]) * vC[j] + vP[i + j] + vCarry;
      vP[i + j] := Cardinal(vProd and $FFFFFFFF);
      vCarry := vProd shr 32;
    end;
    vP[i + 15] := Cardinal(UInt64RAL(vP[i + 15]) + vCarry);
  end;
  vCarry := 0;
  for i := 0 to 31 do
  begin
    vProd := UInt64RAL(vP[i]) + vA[i] + vCarry;
    vP[i] := Cardinal(vProd and $FFFFFFFF);
    vCarry := vProd shr 32;
  end;
  ReduceL(vP);
  Result := WordsToBytes(vP, 57);
  FillChar(vA, SizeOf(vA), 0);
  FillChar(vB, SizeOf(vB), 0);
  FillChar(vC, SizeOf(vC), 0);
  FillChar(vP, SizeOf(vP), 0);
end;

{ True when the little-endian number is below L (public data only). }
function ScalarBelowL(const ABytes: TBytes): boolean;
var
  vW: TRALWords;
  i: IntegerRAL;
begin
  if Length(ABytes) <> 57 then
  begin
    Result := False;
    Exit;
  end;
  WordsFromBytes(vW, ABytes);
  for i := 31 downto 14 do
    if vW[i] <> 0 then
    begin
      Result := False;
      Exit;
    end;
  for i := 13 downto 0 do
  begin
    if vW[i] < cL[i] then
    begin
      Result := True;
      Exit;
    end;
    if vW[i] > cL[i] then
    begin
      Result := False;
      Exit;
    end;
  end;
  Result := False;
end;

{ ---------------------------------------------------------------- points }

procedure PointSetIdentity(var P: TRALEd448Point);
begin
  FillChar(P, SizeOf(P), 0);
  P[1][0] := 1;
  P[2][0] := 1;
end;

{ P3 := P1 + P2: the complete addition law of RFC 8032 section 5.2.4. }
procedure PointAdd(var P3: TRALEd448Point; const P1, P2: TRALEd448Point);
var
  vA, vB, vC, vD, vE, vF, vG, vH, vT1, vT2: TRALGF448;
begin
  RALGF448Mul(vA, P1[2], P2[2]);
  RALGF448Square(vB, vA);
  RALGF448Mul(vC, P1[0], P2[0]);
  RALGF448Mul(vD, P1[1], P2[1]);
  { E = d*C*D with d = -39081 }
  RALGF448Mul(vE, vC, vD);
  RALGF448MulSmall(vE, vE, 39081);
  RALGF448Neg(vE, vE);
  RALGF448Sub(vF, vB, vE);
  RALGF448Add(vG, vB, vE);
  RALGF448Add(vT1, P1[0], P1[1]);
  RALGF448Add(vT2, P2[0], P2[1]);
  RALGF448Mul(vH, vT1, vT2);
  RALGF448Sub(vH, vH, vC);
  RALGF448Sub(vH, vH, vD);
  RALGF448Mul(vT1, vA, vF);
  RALGF448Mul(P3[0], vT1, vH);
  RALGF448Sub(vT2, vD, vC);
  RALGF448Mul(vT1, vA, vG);
  RALGF448Mul(P3[1], vT1, vT2);
  RALGF448Mul(P3[2], vF, vG);
end;

{ P2 := 2 * P1 (RFC 8032 section 5.2.4). }
procedure PointDouble(var P2: TRALEd448Point; const P1: TRALEd448Point);
var
  vB, vC, vD, vE, vH, vJ, vT: TRALGF448;
begin
  RALGF448Add(vT, P1[0], P1[1]);
  RALGF448Square(vB, vT);
  RALGF448Square(vC, P1[0]);
  RALGF448Square(vD, P1[1]);
  RALGF448Add(vE, vC, vD);
  RALGF448Square(vH, P1[2]);
  RALGF448Add(vT, vH, vH);
  RALGF448Sub(vJ, vE, vT);
  RALGF448Sub(vT, vB, vE);
  RALGF448Mul(P2[0], vT, vJ);
  RALGF448Sub(vT, vC, vD);
  RALGF448Mul(P2[1], vE, vT);
  RALGF448Mul(P2[2], vE, vJ);
end;

{ R := AScalar * P, double and add always, the added copy chosen by a mask. }
procedure PointMul(var R: TRALEd448Point; const P: TRALEd448Point; const AScalar: TBytes);
var
  vR, vT: TRALEd448Point;
  i, j: IntegerRAL;
  vBit: UInt64RAL;
begin
  PointSetIdentity(vR);
  for i := 8 * Length(AScalar) - 1 downto 0 do
  begin
    PointDouble(vR, vR);
    PointAdd(vT, vR, P);
    vBit := (AScalar[i shr 3] shr (i and 7)) and 1;
    for j := 0 to 2 do
      RALGF448CondMove(vR[j], vT[j], vBit);
  end;
  R := vR;
  FillChar(vR, SizeOf(vR), 0);
end;

procedure PointBase(var P: TRALEd448Point);
begin
  P[0] := cBaseX;
  P[1] := cBaseY;
  FillChar(P[2], SizeOf(P[2]), 0);
  P[2][0] := 1;
end;

{ The 57-byte encoding of a point: y, then the parity of x in the top bit. }
function PointEncode(const P: TRALEd448Point): TBytes;
var
  vInv, vX, vY: TRALGF448;
  vXB: array[0..55] of Byte;
begin
  Result := nil;
  RALGF448Invert(vInv, P[2]);
  RALGF448Mul(vX, P[0], vInv);
  RALGF448Mul(vY, P[1], vInv);
  SetLength(Result, 57);
  RALGF448Pack(@Result[0], vY);
  RALGF448Pack(@vXB[0], vX);
  Result[56] := Byte((vXB[0] and 1) shl 7);
end;

{ Decodes a 57-byte point; False for a value that is not a point of the curve. }
function PointDecode(const ABytes: TBytes; out P: TRALEd448Point): boolean;
var
  vY, vY2, vU, vV, vX, vT, vT2, vOne, vBack: TRALGF448;
  vYB: array[0..55] of Byte;
  vXB: array[0..55] of Byte;
  vSign: Byte;
  vSame: UInt64RAL;
  i: IntegerRAL;
begin
  Result := False;
  if Length(ABytes) <> 57 then
    Exit;
  vSign := ABytes[56] shr 7;
  if (ABytes[56] and $7F) <> 0 then
    Exit;
  Move(ABytes[0], vYB[0], 56);
  RALGF448Unpack(vY, @vYB[0]);
  { y must be canonical (below p) }
  RALGF448Pack(@vXB[0], vY);
  for i := 0 to 55 do
    if vXB[i] <> vYB[i] then
      Exit;
  FillChar(vOne, SizeOf(vOne), 0);
  vOne[0] := 1;
  RALGF448Square(vY2, vY);
  RALGF448Sub(vU, vY2, vOne);
  { v = d*y^2 - 1 with d = -39081 }
  RALGF448MulSmall(vV, vY2, 39081);
  RALGF448Neg(vV, vV);
  RALGF448Sub(vV, vV, vOne);
  { x = u^3 * v * (u^5 * v^3)^((p-3)/4) }
  RALGF448Square(vT, vU);
  RALGF448Mul(vT, vT, vU);
  RALGF448Mul(vT, vT, vV);
  RALGF448Square(vBack, vU);
  RALGF448Square(vBack, vBack);
  RALGF448Mul(vBack, vBack, vU);
  RALGF448Square(vX, vV);
  RALGF448Mul(vX, vX, vV);
  RALGF448Mul(vT2, vBack, vX);
  RALGF448Pow34(vT2, vT2);
  RALGF448Mul(vX, vT, vT2);
  { check v * x^2 = u }
  RALGF448Square(vT, vX);
  RALGF448Mul(vT, vT, vV);
  vSame := RALGF448Equal(vT, vU);
  if vSame = 0 then
    Exit;
  RALGF448Pack(@vXB[0], vX);
  { x = 0 with the sign bit set is not an encoding }
  vSame := 0;
  for i := 0 to 55 do
    vSame := vSame or vXB[i];
  if (vSame = 0) and (vSign = 1) then
    Exit;
  if (vXB[0] and 1) <> vSign then
    RALGF448Neg(vX, vX);
  P[0] := vX;
  P[1] := vY;
  FillChar(P[2], SizeOf(P[2]), 0);
  P[2][0] := 1;
  Result := True;
end;

function PointsEqual(const A, B: TRALEd448Point): boolean;
var
  vL, vR: TRALGF448;
begin
  RALGF448Mul(vL, A[0], B[2]);
  RALGF448Mul(vR, B[0], A[2]);
  Result := RALGF448Equal(vL, vR) = 1;
  RALGF448Mul(vL, A[1], B[2]);
  RALGF448Mul(vR, B[1], A[2]);
  Result := Result and (RALGF448Equal(vL, vR) = 1);
end;

{ -------------------------------------------------------------- the scheme }

function Concat(const A, B, C, D: TBytes): TBytes;
var
  vPos: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, Length(A) + Length(B) + Length(C) + Length(D));
  vPos := 0;
  if Length(A) > 0 then
    Move(A[0], Result[vPos], Length(A));
  Inc(vPos, Length(A));
  if Length(B) > 0 then
    Move(B[0], Result[vPos], Length(B));
  Inc(vPos, Length(B));
  if Length(C) > 0 then
    Move(C[0], Result[vPos], Length(C));
  Inc(vPos, Length(C));
  if Length(D) > 0 then
    Move(D[0], Result[vPos], Length(D));
end;

{ dom4(0, context) of RFC 8032. }
function Dom4(const AContext: TBytes): TBytes;
begin
  Result := nil;
  if Length(AContext) > 255 then
    raise ERALException.Create('Ed448 context is longer than 255 bytes');
  SetLength(Result, 10 + Length(AContext));
  Move(cDomPrefix[0], Result[0], 8);
  Result[8] := 0;
  Result[9] := Byte(Length(AContext));
  if Length(AContext) > 0 then
    Move(AContext[0], Result[10], Length(AContext));
end;

{ The clamped secret scalar (57 bytes) and the prefix of the seed's hash. }
procedure ExpandSeed(const ASeed: TBytes; out AScalar, APrefix: TBytes);
var
  vHash: TBytes;
begin
  if Length(ASeed) <> 57 then
    raise ERALException.Create('Ed448 needs a 57-byte seed');
  vHash := RALSHAKE256(ASeed, 114);
  SetLength(AScalar, 57);
  Move(vHash[0], AScalar[0], 57);
  AScalar[0] := AScalar[0] and $FC;
  AScalar[55] := AScalar[55] or $80;
  AScalar[56] := 0;
  SetLength(APrefix, 57);
  Move(vHash[57], APrefix[0], 57);
  FillChar(vHash[0], Length(vHash), 0);
end;

function RALEd448PublicKey(const ASeed: TBytes): TBytes;
var
  vS, vPrefix: TBytes;
  vB, vA: TRALEd448Point;
begin
  ExpandSeed(ASeed, vS, vPrefix);
  PointBase(vB);
  PointMul(vA, vB, vS);
  Result := PointEncode(vA);
  FillChar(vS[0], Length(vS), 0);
  FillChar(vPrefix[0], Length(vPrefix), 0);
  FillChar(vA, SizeOf(vA), 0);
end;

function RALEd448Sign(const AMessage, ASeed, AContext: TBytes): TBytes;
var
  vS, vPrefix, vDom, vR, vREnc, vK, vSig, vPub: TBytes;
  vB, vP: TRALEd448Point;
begin
  Result := nil;
  vDom := Dom4(AContext);
  ExpandSeed(ASeed, vS, vPrefix);
  PointBase(vB);
  PointMul(vP, vB, vS);
  vPub := PointEncode(vP);
  vR := ScalarFromBytes(RALSHAKE256(Concat(vDom, vPrefix, AMessage, nil), 114));
  PointMul(vP, vB, vR);
  vREnc := PointEncode(vP);
  vK := ScalarFromBytes(RALSHAKE256(Concat(vDom, vREnc, vPub, AMessage), 114));
  vSig := ScalarMulAdd(vR, vK, vS);
  SetLength(Result, 114);
  Move(vREnc[0], Result[0], 57);
  Move(vSig[0], Result[57], 57);
  FillChar(vS[0], Length(vS), 0);
  FillChar(vPrefix[0], Length(vPrefix), 0);
  FillChar(vR[0], Length(vR), 0);
  FillChar(vSig[0], Length(vSig), 0);
  FillChar(vP, SizeOf(vP), 0);
end;

function RALEd448Verify(const AMessage, ASignature, APublicKey, AContext: TBytes): boolean;
var
  vR, vA, vB, vLeft, vRight, vT: TRALEd448Point;
  vREnc, vSEnc, vK: TBytes;
begin
  Result := False;
  if (Length(ASignature) <> 114) or (Length(APublicKey) <> 57) then
    Exit;
  SetLength(vREnc, 57);
  Move(ASignature[0], vREnc[0], 57);
  SetLength(vSEnc, 57);
  Move(ASignature[57], vSEnc[0], 57);
  if not ScalarBelowL(vSEnc) then
    Exit;
  if not PointDecode(vREnc, vR) then
    Exit;
  if not PointDecode(APublicKey, vA) then
    Exit;
  vK := ScalarFromBytes(RALSHAKE256(Concat(Dom4(AContext), vREnc, APublicKey, AMessage), 114));
  PointBase(vB);
  PointMul(vLeft, vB, vSEnc);
  PointMul(vT, vA, vK);
  PointAdd(vRight, vR, vT);
  { cofactor 4: compare after two doublings }
  PointDouble(vLeft, vLeft);
  PointDouble(vLeft, vLeft);
  PointDouble(vRight, vRight);
  PointDouble(vRight, vRight);
  Result := PointsEqual(vLeft, vRight);
end;

procedure RALEd448GenerateKeyPair(out ASeed, APublic: TBytes);
begin
  ASeed := RandomBytes(57);
  APublic := RALEd448PublicKey(ASeed);
end;

end.
