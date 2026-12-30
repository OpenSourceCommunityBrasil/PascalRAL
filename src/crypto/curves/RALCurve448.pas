/// Field arithmetic of GF(2^448-2^224-1) and X448 (RFC 7748), pure Pascal, no library.
unit RALCurve448;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{ the limbs wrap by design (masks and carries): no overflow checks }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALTools;

type
  { An element of GF(2^448-2^224-1): sixteen limbs of 28 bits, little-endian. Between
    operations the limbs stay a little above 2^28 at most, so a product of two limbs
    and the sum of sixteen of them fit in 64 bits. Nothing here branches on a value
    or indexes a table by one. }
  TRALGF448 = array[0..15] of UInt64RAL;

{ Reduces the limbs back to about 28 bits, folding what leaves the top. }
procedure RALGF448Carry(var AValue: TRALGF448);
{ AOut := A + B. }
procedure RALGF448Add(var AOut: TRALGF448; const A, B: TRALGF448);
{ AOut := A - B. }
procedure RALGF448Sub(var AOut: TRALGF448; const A, B: TRALGF448);
{ AOut := A * B. }
procedure RALGF448Mul(var AOut: TRALGF448; const A, B: TRALGF448);
{ AOut := A * A. }
procedure RALGF448Square(var AOut: TRALGF448; const A: TRALGF448);
{ AOut := A * AFactor, for a factor below 2^20. }
procedure RALGF448MulSmall(var AOut: TRALGF448; const A: TRALGF448; AFactor: UInt64RAL);
{ AOut := -A. }
procedure RALGF448Neg(var AOut: TRALGF448; const A: TRALGF448);
{ AOut := 1 / A (A^(p-2); zero stays zero). }
procedure RALGF448Invert(var AOut: TRALGF448; const A: TRALGF448);
{ AOut := A^((p-3)/4), the exponent of the square root of RFC 8032 section 5.2.3. }
procedure RALGF448Pow34(var AOut: TRALGF448; const A: TRALGF448);
{ Swaps A and B when ASwap is 1 and leaves them when it is 0, with no branch. }
procedure RALGF448CondSwap(var A, B: TRALGF448; ASwap: UInt64RAL);
{ Sets A to B when AMove is 1 and leaves it when it is 0, with no branch. }
procedure RALGF448CondMove(var A: TRALGF448; const B: TRALGF448; AMove: UInt64RAL);
{ Writes the canonical value of AValue as 56 little-endian bytes. }
procedure RALGF448Pack(AOut: PByte; const AValue: TRALGF448);
{ Reads 56 little-endian bytes (any value below 2^448, canonical or not). }
procedure RALGF448Unpack(var AOut: TRALGF448; AIn: PByte);
{ 1 when the canonical values of A and B are equal, else 0, in constant time. }
function RALGF448Equal(const A, B: TRALGF448): UInt64RAL;

{ X448 (RFC 7748 section 5): AScalar (56 bytes) times the point whose u-coordinate
  is APoint (56 bytes). }
function RALX448(const AScalar, APoint: TBytes): TBytes;
{ X448 of AScalar with the base point (u = 5). }
function RALX448Base(const AScalar: TBytes): TBytes;
{ A key pair from 56 random bytes: the private key and its public key. }
procedure RALX448GenerateKeyPair(out APrivate, APublic: TBytes);

implementation

const
  cMask28 = UInt64RAL($0FFFFFFF);
  { p-2 and (p-3)/4 as little-endian bytes: public exponents. }
  cPm2: array[0..55] of Byte = (
    $fd, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $fe, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff);
  cP34: array[0..55] of Byte = (
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $bf, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff,
    $ff, $ff, $ff, $ff, $ff, $3f);
  { p limbs, and 2p limbs for the subtraction. }
  cP: TRALGF448 = ($fffffff, $fffffff, $fffffff, $fffffff, $fffffff, $fffffff,
    $fffffff, $fffffff, $ffffffe, $fffffff, $fffffff, $fffffff, $fffffff,
    $fffffff, $fffffff, $fffffff);
  c2P: TRALGF448 = ($1ffffffe, $1ffffffe, $1ffffffe, $1ffffffe, $1ffffffe,
    $1ffffffe, $1ffffffe, $1ffffffe, $1ffffffc, $1ffffffe, $1ffffffe, $1ffffffe,
    $1ffffffe, $1ffffffe, $1ffffffe, $1ffffffe);

procedure RALGF448Carry(var AValue: TRALGF448);
var
  i: IntegerRAL;
  vC: UInt64RAL;
begin
  vC := 0;
  for i := 0 to 15 do
  begin
    AValue[i] := AValue[i] + vC;
    vC := AValue[i] shr 28;
    AValue[i] := AValue[i] and cMask28;
  end;
  { 2^448 = 2^224 + 1 }
  AValue[0] := AValue[0] + vC;
  AValue[8] := AValue[8] + vC;
end;

procedure RALGF448Add(var AOut: TRALGF448; const A, B: TRALGF448);
var
  i: IntegerRAL;
begin
  for i := 0 to 15 do
    AOut[i] := A[i] + B[i];
  RALGF448Carry(AOut);
end;

procedure RALGF448Sub(var AOut: TRALGF448; const A, B: TRALGF448);
var
  i: IntegerRAL;
begin
  for i := 0 to 15 do
    AOut[i] := A[i] + c2P[i] - B[i];
  RALGF448Carry(AOut);
end;

procedure RALGF448Neg(var AOut: TRALGF448; const A: TRALGF448);
var
  i: IntegerRAL;
begin
  for i := 0 to 15 do
    AOut[i] := c2P[i] - A[i];
  RALGF448Carry(AOut);
end;

procedure RALGF448Mul(var AOut: TRALGF448; const A, B: TRALGF448);
var
  vC: array[0..31] of UInt64RAL;
  i, j, k: IntegerRAL;
  vT: UInt64RAL;
begin
  FillChar(vC, SizeOf(vC), 0);
  for i := 0 to 15 do
    for j := 0 to 15 do
      vC[i + j] := vC[i + j] + A[i] * B[j];
  for k := 0 to 30 do
  begin
    vC[k + 1] := vC[k + 1] + (vC[k] shr 28);
    vC[k] := vC[k] and cMask28;
  end;
  { 2^(28k) for k >= 16 is 2^(28(k-16)) * (2^224 + 1) }
  for k := 31 downto 16 do
  begin
    vT := vC[k];
    vC[k - 16] := vC[k - 16] + vT;
    vC[k - 8] := vC[k - 8] + vT;
  end;
  for i := 0 to 15 do
    AOut[i] := vC[i];
  RALGF448Carry(AOut);
  RALGF448Carry(AOut);
end;

procedure RALGF448Square(var AOut: TRALGF448; const A: TRALGF448);
begin
  RALGF448Mul(AOut, A, A);
end;

procedure RALGF448MulSmall(var AOut: TRALGF448; const A: TRALGF448; AFactor: UInt64RAL);
var
  i: IntegerRAL;
begin
  for i := 0 to 15 do
    AOut[i] := A[i] * AFactor;
  RALGF448Carry(AOut);
  RALGF448Carry(AOut);
end;

{ AOut := A^AExp for a public exponent whose highest set bit is ATop. }
procedure GFPow(var AOut: TRALGF448; const A: TRALGF448; AExp: PByte; ATop: IntegerRAL);
var
  vR, vT: TRALGF448;
  i: IntegerRAL;
begin
  { the exponent is a public constant: the loop may follow its bits }
  vR := A;
  for i := ATop - 1 downto 0 do
  begin
    RALGF448Square(vR, vR);
    if ((PByteArray(AExp)^[i shr 3] shr (i and 7)) and 1) <> 0 then
    begin
      RALGF448Mul(vT, vR, A);
      vR := vT;
    end;
  end;
  AOut := vR;
end;

procedure RALGF448Invert(var AOut: TRALGF448; const A: TRALGF448);
begin
  GFPow(AOut, A, @cPm2[0], 447);
end;

procedure RALGF448Pow34(var AOut: TRALGF448; const A: TRALGF448);
begin
  GFPow(AOut, A, @cP34[0], 445);
end;

procedure RALGF448CondSwap(var A, B: TRALGF448; ASwap: UInt64RAL);
var
  i: IntegerRAL;
  vMask, vT: UInt64RAL;
begin
  vMask := UInt64RAL(0) - ASwap;
  for i := 0 to 15 do
  begin
    vT := vMask and (A[i] xor B[i]);
    A[i] := A[i] xor vT;
    B[i] := B[i] xor vT;
  end;
end;

procedure RALGF448CondMove(var A: TRALGF448; const B: TRALGF448; AMove: UInt64RAL);
var
  i: IntegerRAL;
  vMask: UInt64RAL;
begin
  vMask := UInt64RAL(0) - AMove;
  for i := 0 to 15 do
    A[i] := A[i] xor (vMask and (A[i] xor B[i]));
end;

procedure Freeze(var AValue: TRALGF448; out AOut: TRALGF448);
var
  vT: TRALGF448;
  i: IntegerRAL;
  vB: UInt64RAL;
begin
  AOut := AValue;
  RALGF448Carry(AOut);
  RALGF448Carry(AOut);
  RALGF448Carry(AOut);
  { the value is below 2^448 < 2p: one conditional subtraction of p }
  vB := 0;
  for i := 0 to 15 do
  begin
    vT[i] := AOut[i] - cP[i] - vB;
    vB := (vT[i] shr 63) and 1;
    vT[i] := vT[i] and cMask28;
  end;
  RALGF448CondMove(AOut, vT, 1 - vB);
end;

procedure RALGF448Pack(AOut: PByte; const AValue: TRALGF448);
var
  vF, vV: TRALGF448;
  i, j: IntegerRAL;
  vW: UInt64RAL;
begin
  vV := AValue;
  Freeze(vV, vF);
  for i := 0 to 7 do
  begin
    vW := vF[2 * i] or (vF[2 * i + 1] shl 28);
    for j := 0 to 6 do
      PByteArray(AOut)^[7 * i + j] := Byte((vW shr (8 * j)) and $FF);
  end;
  FillChar(vF, SizeOf(vF), 0);
end;

procedure RALGF448Unpack(var AOut: TRALGF448; AIn: PByte);
var
  i, j: IntegerRAL;
  vW: UInt64RAL;
begin
  for i := 0 to 7 do
  begin
    vW := 0;
    for j := 0 to 6 do
      vW := vW or (UInt64RAL(PByteArray(AIn)^[7 * i + j]) shl (8 * j));
    AOut[2 * i] := vW and cMask28;
    AOut[2 * i + 1] := vW shr 28;
  end;
end;

function RALGF448Equal(const A, B: TRALGF448): UInt64RAL;
var
  vFA, vFB, vA, vB: TRALGF448;
  i: IntegerRAL;
  vD: UInt64RAL;
begin
  vA := A;
  vB := B;
  Freeze(vA, vFA);
  Freeze(vB, vFB);
  vD := 0;
  for i := 0 to 15 do
    vD := vD or (vFA[i] xor vFB[i]);
  { vD is below 2^28: 0 gives 1, anything else 0 }
  Result := ((vD - 1) shr 63) and 1;
end;

function RALX448(const AScalar, APoint: TBytes): TBytes;
var
  vK: array[0..55] of Byte;
  vX1, vX2, vZ2, vX3, vZ3, vA, vAA, vB, vBB, vE, vC, vD, vDA, vCB, vT: TRALGF448;
  vInt: IntegerRAL;
  vBit, vSwap: UInt64RAL;
begin
  Result := nil;
  if (Length(AScalar) <> 56) or (Length(APoint) <> 56) then
    raise ERALException.Create('X448 needs a 56-byte scalar and a 56-byte point');
  Move(AScalar[0], vK[0], 56);
  vK[0] := vK[0] and 252;
  vK[55] := vK[55] or 128;
  RALGF448Unpack(vX1, @APoint[0]);
  FillChar(vX2, SizeOf(vX2), 0);
  vX2[0] := 1;
  FillChar(vZ2, SizeOf(vZ2), 0);
  vX3 := vX1;
  FillChar(vZ3, SizeOf(vZ3), 0);
  vZ3[0] := 1;
  vSwap := 0;
  for vInt := 447 downto 0 do
  begin
    vBit := (vK[vInt shr 3] shr (vInt and 7)) and 1;
    vSwap := vSwap xor vBit;
    RALGF448CondSwap(vX2, vX3, vSwap);
    RALGF448CondSwap(vZ2, vZ3, vSwap);
    vSwap := vBit;
    RALGF448Add(vA, vX2, vZ2);
    RALGF448Square(vAA, vA);
    RALGF448Sub(vB, vX2, vZ2);
    RALGF448Square(vBB, vB);
    RALGF448Sub(vE, vAA, vBB);
    RALGF448Add(vC, vX3, vZ3);
    RALGF448Sub(vD, vX3, vZ3);
    RALGF448Mul(vDA, vD, vA);
    RALGF448Mul(vCB, vC, vB);
    RALGF448Add(vT, vDA, vCB);
    RALGF448Square(vX3, vT);
    RALGF448Sub(vT, vDA, vCB);
    RALGF448Square(vT, vT);
    RALGF448Mul(vZ3, vX1, vT);
    RALGF448Mul(vX2, vAA, vBB);
    RALGF448MulSmall(vT, vE, 39081);
    RALGF448Add(vT, vAA, vT);
    RALGF448Mul(vZ2, vE, vT);
  end;
  RALGF448CondSwap(vX2, vX3, vSwap);
  RALGF448CondSwap(vZ2, vZ3, vSwap);
  RALGF448Invert(vT, vZ2);
  RALGF448Mul(vX2, vX2, vT);
  SetLength(Result, 56);
  RALGF448Pack(@Result[0], vX2);
  FillChar(vK, SizeOf(vK), 0);
end;

function RALX448Base(const AScalar: TBytes): TBytes;
var
  vBase: TBytes;
begin
  SetLength(vBase, 56);
  FillChar(vBase[0], 56, 0);
  vBase[0] := 5;
  Result := RALX448(AScalar, vBase);
end;

procedure RALX448GenerateKeyPair(out APrivate, APublic: TBytes);
begin
  APrivate := RandomBytes(56);
  APublic := RALX448Base(APrivate);
end;

end.
