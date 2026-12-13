/// Decimal text to double, correctly rounded and the same on every compiler.
unit RALFloatText;

{$IFDEF FPC}
{$mode delphi}
{$H+}
{$ENDIF}

{$I ..\core\PascalRAL.inc}

{ the 128-bit products wrap around on purpose }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  RALTypes;

type
  { What RALParseDouble found: a number in range, a number too large for a
    double, or text outside the grammar. }
  TRALDoubleParse = (rdpNumber, rdpOverflow, rdpInvalid);

{ Reads ALength bytes at AText as a decimal number and gives the double nearest
  to it (ties to even), with integer arithmetic only, so every compiler and FPU
  mode gives the same bits. The grammar is an optional sign, digits with an
  optional '.' (at least one digit) and an optional exponent ('e' or 'E', an
  optional sign, digits); no blanks, no locale. A value too small for a
  double gives a zero of its sign; one past the largest gives rdpOverflow and
  AValue 0. }
function RALParseDouble(AText: PAnsiChar; ALength: IntegerRAL;
  out AValue: Double): TRALDoubleParse; overload;
/// The same for a whole text.
function RALParseDouble(const AText: StringRAL; out AValue: Double): TRALDoubleParse; overload; inline;

implementation

const
  /// Smallest decimal exponent of the table.
  cMinExp10 = -342;
  /// Largest decimal exponent of the table.
  cMaxExp10 = 308;

  /// Digits the exact conversion keeps; beyond them only "nonzero" counts.
  cDecimalDigits = 800;
  /// Largest shift of the exact conversion in one pass (9 * 2^28 fits 32 bits).
  cMaxShift = 28;

type
  /// What Eisel-Lemire found: the bits, an overflow, or nothing it can be sure of.
  TRALLemire = (rlBits, rlOverflow, rlUndecided);

  { A decimal number 0.D[0] D[1] ... D[ND - 1] * 10^DP with digits as values,
    for the exact conversion; Trunc says nonzero digits were dropped. }
  TRALDecimal = record
    /// The digits, most significant first.
    D: array[0..cDecimalDigits - 1] of Byte;
    /// Digits in use.
    ND: IntegerRAL;
    /// Position of the decimal point.
    DP: IntegerRAL;
    /// Nonzero digits were dropped after D[ND - 1].
    Trunc: Boolean;
  end;

var
  { The 128 most significant bits of 10^q for q in cMinExp10..cMaxExp10,
    truncated, as (high 64 bits, low 64 bits): the table of Eisel-Lemire,
    filled once by BuildPowers. }
  gPow10: array[cMinExp10..cMaxExp10, 0..1] of UInt64;

{ Fills gPow10 exactly, on 16-bit limbs: 5^q by multiplying for q >= 0, and
  floor(2^1024 / 5^n) by dividing for q = -n (a floor of a floor is the floor);
  each row is the top 128 bits of that number. }
procedure BuildPowers;
const
  { the number starts at this limb, times 2^128, so a row of a small 5^q reads
    whole limbs too }
  cBase = 8;
  cLimbs = cBase + 66;
var
  vNum: array[0..cLimbs - 1] of Cardinal;
  vTop, vExp, vInt: IntegerRAL;
  vCur, vRest: Cardinal;

  procedure TakeRow(AExp10: IntegerRAL);
  var
    vBits, vPos, vChunk: IntegerRAL;
    vWord: Cardinal;
    vHi, vLo: UInt64;
  begin
    vBits := vTop * 16;
    vWord := vNum[vTop];
    while vWord <> 0 do
    begin
      Inc(vBits);
      vWord := vWord shr 1;
    end;
    vHi := 0;
    vLo := 0;
    for vChunk := 7 downto 0 do
    begin
      vPos := vBits - 128 + vChunk * 16;
      vWord := ((vNum[vPos div 16] shr (vPos mod 16)) or
        (vNum[vPos div 16 + 1] shl (16 - vPos mod 16))) and $FFFF;
      if vChunk >= 4 then
        vHi := (vHi shl 16) or vWord
      else
        vLo := (vLo shl 16) or vWord;
    end;
    gPow10[AExp10, 0] := vHi;
    gPow10[AExp10, 1] := vLo;
  end;

begin
  FillChar(vNum, SizeOf(vNum), 0);
  vNum[cBase] := 1;
  vTop := cBase;
  for vExp := 0 to cMaxExp10 do
  begin
    if vExp > 0 then
    begin
      vRest := 0;
      for vInt := cBase to vTop do
      begin
        vCur := vNum[vInt] * 5 + vRest;
        vNum[vInt] := vCur and $FFFF;
        vRest := vCur shr 16;
      end;
      if vRest <> 0 then
      begin
        Inc(vTop);
        vNum[vTop] := vRest;
      end;
    end;
    TakeRow(vExp);
  end;
  FillChar(vNum, SizeOf(vNum), 0);
  vTop := cBase + 64;
  vNum[vTop] := 1;
  for vExp := 1 to -cMinExp10 do
  begin
    vRest := 0;
    for vInt := vTop downto cBase do
    begin
      vCur := (vRest shl 16) or vNum[vInt];
      vNum[vInt] := vCur div 5;
      vRest := vCur - vNum[vInt] * 5;
    end;
    while vNum[vTop] = 0 do
      Dec(vTop);
    TakeRow(-vExp);
  end;
end;

{$IF DEFINED(RALAsmX86) AND NOT DEFINED(FPC)}
/// The 128-bit product of A and B: four 32-bit MULs, no helper calls.
procedure Mul64(A, B: UInt64; out AHi, ALo: UInt64);
asm
        push    ebx
        push    esi
        push    edi
        mov     esi, eax
        mov     edi, edx
        mov     eax, dword ptr [A]
        mul     dword ptr [B]
        mov     dword ptr [edi], eax
        mov     ebx, edx
        mov     eax, dword ptr [A + 4]
        mul     dword ptr [B + 4]
        mov     dword ptr [esi], eax
        mov     dword ptr [esi + 4], edx
        mov     eax, dword ptr [A + 4]
        mul     dword ptr [B]
        add     ebx, eax
        adc     dword ptr [esi], edx
        adc     dword ptr [esi + 4], 0
        mov     eax, dword ptr [A]
        mul     dword ptr [B + 4]
        add     ebx, eax
        adc     dword ptr [esi], edx
        adc     dword ptr [esi + 4], 0
        mov     dword ptr [edi + 4], ebx
        pop     edi
        pop     esi
        pop     ebx
end;
{$ELSE}
/// The 128-bit product of A and B.
procedure Mul64(A, B: UInt64; out AHi, ALo: UInt64);
var
  vA0, vA1, vB0, vB1, vP00, vP01, vP10, vMid: UInt64;
begin
  vA0 := A and $FFFFFFFF;
  vA1 := A shr 32;
  vB0 := B and $FFFFFFFF;
  vB1 := B shr 32;
  vP00 := vA0 * vB0;
  vP01 := vA0 * vB1;
  vP10 := vA1 * vB0;
  vMid := (vP00 shr 32) + (vP01 and $FFFFFFFF) + (vP10 and $FFFFFFFF);
  ALo := (vMid shl 32) or (vP00 and $FFFFFFFF);
  AHi := vA1 * vB1 + (vP01 shr 32) + (vP10 shr 32) + (vMid shr 32);
end;
{$IFEND}

/// Leading zero bits of a nonzero A, on 32-bit halves.
function LeadingZeros(A: UInt64): IntegerRAL; inline;
var
  vWord: Cardinal;
begin
  vWord := Cardinal(A shr 32);
  Result := 0;
  if vWord = 0 then
  begin
    vWord := Cardinal(A);
    Result := 32;
  end;
  if (vWord shr 16) = 0 then
  begin
    Inc(Result, 16);
    vWord := vWord shl 16;
  end;
  if (vWord shr 24) = 0 then
  begin
    Inc(Result, 8);
    vWord := vWord shl 8;
  end;
  if (vWord shr 28) = 0 then
  begin
    Inc(Result, 4);
    vWord := vWord shl 4;
  end;
  if (vWord shr 30) = 0 then
  begin
    Inc(Result, 2);
    vWord := vWord shl 2;
  end;
  if (vWord shr 31) = 0 then
    Inc(Result);
end;

{ The bits of the double nearest AMantissa * 10^AExp10 by Eisel-Lemire, with
  AMantissa > 0 and AExp10 in the table. The product is known to within two
  units of its 128th bit: rlUndecided when that may straddle a rounding point
  (a tie), and the exact conversion decides. }
function EiselLemire(AMantissa: UInt64; AExp10: IntegerRAL; out ABits: UInt64): TRALLemire;
var
  vClz, vExp2, vMsb, vLog, vShift: IntegerRAL;
  vXHi, vXLo, vYHi, vYLo, vMergedHi, vMergedLo, vMant, vRest, vHalf: UInt64;
  vMerged: Boolean;
begin
  Result := rlUndecided;
  ABits := 0;
  vMerged := False;
  vClz := LeadingZeros(AMantissa);
  AMantissa := AMantissa shl vClz;
  { floor(AExp10 * log2(10)) }
  vLog := 217706 * AExp10;
  if vLog >= 0 then
    vLog := vLog shr 16
  else
    vLog := -((65535 - vLog) shr 16);
  vExp2 := vLog + 64 + 1023 - vClz;
  Mul64(AMantissa, gPow10[AExp10, 0], vXHi, vXLo);
  if ((vXHi and $1FF) = $1FF) and (vXLo + AMantissa < AMantissa) then
  begin
    { the low half of the power may carry into the bits kept }
    Mul64(AMantissa, gPow10[AExp10, 1], vYHi, vYLo);
    vMergedHi := vXHi;
    vMergedLo := vXLo + vYHi;
    if vMergedLo < vXLo then
      Inc(vMergedHi);
    if ((vMergedHi and $1FF) = $1FF) and (vMergedLo + 1 = 0) and
       (vYLo + AMantissa < AMantissa) then
      Exit;
    vXHi := vMergedHi;
    vXLo := vMergedLo;
    vMerged := True;
  end;
  vMsb := IntegerRAL(vXHi shr 63);
  vExp2 := vExp2 - (1 xor vMsb);
  if vExp2 <= 0 then
  begin
    { subnormal: the multiple of 2^-1074 nearest the product, which lies in
      [X, X + 2) once both halves of the power are in }
    if not vMerged then
    begin
      Mul64(AMantissa, gPow10[AExp10, 1], vYHi, vYLo);
      vXLo := vXLo + vYHi;
      if vXLo < vYHi then
        Inc(vXHi);
    end;
    vShift := 11 + vMsb - vExp2;
    if vShift > 64 then
    begin
      { below half of 2^-1074 }
      if (vShift > 65) or (vXHi <> High(UInt64)) or (vXLo <> High(UInt64)) then
        Result := rlBits;
      Exit;
    end;
    if vShift = 64 then
    begin
      vMant := 0;
      vRest := vXHi;
    end
    else
    begin
      vMant := vXHi shr vShift;
      vRest := vXHi and ((UInt64(1) shl vShift) - 1);
    end;
    vHalf := UInt64(1) shl (vShift - 1);
    if ((vRest = vHalf) and (vXLo = 0)) or
       ((vRest = vHalf - 1) and (vXLo = High(UInt64))) then
      Exit;
    if (vRest > vHalf) or ((vRest = vHalf) and (vXLo <> 0)) then
      Inc(vMant);
    { 2^52 here is the smallest normal, with the same bits }
    ABits := vMant;
    Result := rlBits;
    Exit;
  end;
  vMant := vXHi shr (vMsb + 9);
  { exactly halfway: ties to even need the exact value }
  if (vXLo = 0) and ((vXHi and $1FF) = 0) and ((vMant and 3) = 1) then
    Exit;
  vMant := (vMant + (vMant and 1)) shr 1;
  if (vMant shr 53) > 0 then
  begin
    vMant := vMant shr 1;
    Inc(vExp2);
  end;
  if vExp2 >= $7FF then
  begin
    Result := rlOverflow;
    Exit;
  end;
  ABits := (UInt64(vExp2) shl 52) or (vMant and UInt64($000FFFFFFFFFFFFF));
  Result := rlBits;
end;

/// Drops trailing zero digits.
procedure DecimalTrim(var A: TRALDecimal);
begin
  while (A.ND > 0) and (A.D[A.ND - 1] = 0) do
    Dec(A.ND);
  if A.ND = 0 then
    A.DP := 0;
end;

/// Multiplies A by 2^AShift, AShift <= cMaxShift.
procedure DecimalLeftShift(var A: TRALDecimal; AShift: IntegerRAL);
var
  vBuf: array[0..cDecimalDigits + 9] of Byte;
  vRead, vWrite, vCount: IntegerRAL;
  vNum, vQuo: Cardinal;
begin
  { written from the right; 2^28 adds at most 9 digits }
  vWrite := cDecimalDigits + 10;
  vNum := 0;
  for vRead := A.ND - 1 downto 0 do
  begin
    vNum := vNum + (Cardinal(A.D[vRead]) shl AShift);
    vQuo := vNum div 10;
    Dec(vWrite);
    vBuf[vWrite] := Byte(vNum - vQuo * 10);
    vNum := vQuo;
  end;
  while vNum > 0 do
  begin
    vQuo := vNum div 10;
    Dec(vWrite);
    vBuf[vWrite] := Byte(vNum - vQuo * 10);
    vNum := vQuo;
  end;
  vCount := cDecimalDigits + 10 - vWrite;
  Inc(A.DP, vCount - A.ND);
  if vCount > cDecimalDigits then
  begin
    for vRead := vWrite + cDecimalDigits to cDecimalDigits + 9 do
      if vBuf[vRead] <> 0 then
        A.Trunc := True;
    vCount := cDecimalDigits;
  end;
  Move(vBuf[vWrite], A.D[0], vCount);
  A.ND := vCount;
  DecimalTrim(A);
end;

/// Divides A by 2^AShift, AShift <= cMaxShift.
procedure DecimalRightShift(var A: TRALDecimal; AShift: IntegerRAL);
var
  vRead, vWrite: IntegerRAL;
  vNum, vMask, vDigit: Cardinal;
begin
  vRead := 0;
  vWrite := 0;
  vNum := 0;
  { enough leading digits for the first quotient digit }
  while (vNum shr AShift) = 0 do
  begin
    if vRead >= A.ND then
    begin
      if vNum = 0 then
      begin
        A.ND := 0;
        Exit;
      end;
      while (vNum shr AShift) = 0 do
      begin
        vNum := vNum * 10;
        Inc(vRead);
      end;
      Break;
    end;
    vNum := vNum * 10 + A.D[vRead];
    Inc(vRead);
  end;
  Dec(A.DP, vRead - 1);
  vMask := (Cardinal(1) shl AShift) - 1;
  while vRead < A.ND do
  begin
    vDigit := vNum shr AShift;
    vNum := vNum and vMask;
    A.D[vWrite] := Byte(vDigit);
    Inc(vWrite);
    vNum := vNum * 10 + A.D[vRead];
    Inc(vRead);
  end;
  while vNum > 0 do
  begin
    vDigit := vNum shr AShift;
    vNum := vNum and vMask;
    if vWrite < cDecimalDigits then
    begin
      A.D[vWrite] := Byte(vDigit);
      Inc(vWrite);
    end
    else if vDigit > 0 then
      A.Trunc := True;
    vNum := vNum * 10;
  end;
  A.ND := vWrite;
  DecimalTrim(A);
end;

/// Multiplies A by 2^AShift (divides for a negative AShift).
procedure DecimalShift(var A: TRALDecimal; AShift: IntegerRAL);
begin
  if A.ND = 0 then
    Exit;
  while AShift > cMaxShift do
  begin
    DecimalLeftShift(A, cMaxShift);
    Dec(AShift, cMaxShift);
  end;
  while AShift < -cMaxShift do
  begin
    DecimalRightShift(A, cMaxShift);
    Inc(AShift, cMaxShift);
  end;
  if AShift > 0 then
    DecimalLeftShift(A, AShift)
  else if AShift < 0 then
    DecimalRightShift(A, -AShift);
end;

/// The integer part of A rounded to nearest, ties to even.
function DecimalRoundedInteger(const A: TRALDecimal): UInt64;
var
  vInt: IntegerRAL;
  vUp: Boolean;
begin
  Result := 0;
  vInt := 0;
  while (vInt < A.DP) and (vInt < A.ND) do
  begin
    Result := Result * 10 + A.D[vInt];
    Inc(vInt);
  end;
  while vInt < A.DP do
  begin
    Result := Result * 10;
    Inc(vInt);
  end;
  if (A.DP < 0) or (A.DP >= A.ND) then
    vUp := False
  else if (A.D[A.DP] = 5) and (A.DP + 1 = A.ND) then
    { exactly halfway, unless digits were dropped }
    vUp := A.Trunc or ((A.DP > 0) and Odd(A.D[A.DP - 1]))
  else
    vUp := A.D[A.DP] >= 5;
  if vUp then
    Inc(Result);
end;

{ The bits of the double nearest A (positive, trimmed), exactly; False when it
  is past the largest double. Scales A by powers of two into [0.5, 1), then
  takes 53 bits. }
function DecimalToBits(var A: TRALDecimal; out ABits: UInt64): Boolean;
const
  cPowTab: array[0..8] of IntegerRAL = (1, 3, 6, 9, 13, 16, 19, 23, 26);
var
  vExp, vShift: IntegerRAL;
  vMant: UInt64;
begin
  ABits := 0;
  Result := A.DP <= 310;
  if (not Result) or (A.ND = 0) or (A.DP < -330) then
    Exit;
  vExp := 0;
  while A.DP > 0 do
  begin
    if A.DP >= 9 then
      vShift := 27
    else
      vShift := cPowTab[A.DP];
    DecimalShift(A, -vShift);
    Inc(vExp, vShift);
  end;
  while (A.DP < 0) or ((A.DP = 0) and (A.D[0] < 5)) do
  begin
    if -A.DP >= 9 then
      vShift := 27
    else
      vShift := cPowTab[-A.DP];
    DecimalShift(A, vShift);
    Dec(vExp, vShift);
  end;
  { [0.5, 1) to [1, 2), and up to the smallest exponent }
  Dec(vExp);
  if vExp < -1022 then
  begin
    vShift := -1022 - vExp;
    DecimalShift(A, -vShift);
    Inc(vExp, vShift);
  end;
  Result := vExp + 1023 < $7FF;
  if not Result then
    Exit;
  DecimalShift(A, 53);
  vMant := DecimalRoundedInteger(A);
  if vMant = UInt64(2) shl 52 then
  begin
    vMant := vMant shr 1;
    Inc(vExp);
    Result := vExp + 1023 < $7FF;
    if not Result then
      Exit;
  end;
  if (vMant and (UInt64(1) shl 52)) = 0 then
    vExp := -1023;
  ABits := (vMant and UInt64($000FFFFFFFFFFFFF)) or (UInt64(vExp + 1023) shl 52);
end;

{ The exact conversion of the mantissa digits at AText (sign already read,
  grammar already checked) times 10^AExp10, for what Eisel-Lemire cannot
  decide; False on overflow. }
function SlowBits(AText, AEnd: PAnsiChar; AExp10: Int64; out ABits: UInt64): Boolean;
var
  vDec: TRALDecimal;
  vDot: Boolean;
  vPoint: Int64;
begin
  vDec.ND := 0;
  vDec.Trunc := False;
  vDot := False;
  vPoint := 0;
  while AText < AEnd do
  begin
    if AText^ = '.' then
      vDot := True
    else if (vDec.ND = 0) and (AText^ = '0') then
    begin
      if vDot then
        Dec(vPoint);
    end
    else
    begin
      if not vDot then
        Inc(vPoint);
      if vDec.ND < cDecimalDigits then
      begin
        vDec.D[vDec.ND] := Ord(AText^) - Ord('0');
        Inc(vDec.ND);
      end
      else if AText^ <> '0' then
        vDec.Trunc := True;
    end;
    Inc(AText);
  end;
  vPoint := vPoint + AExp10;
  if vPoint > 100000 then
    vPoint := 100000
  else if vPoint < -100000 then
    vPoint := -100000;
  vDec.DP := IntegerRAL(vPoint);
  DecimalTrim(vDec);
  Result := DecimalToBits(vDec, ABits);
end;

{ The bits of AMantissa * 10^AExp10 for -27 <= AExp10 < 0 when 5^-AExp10
  divides AMantissa, so that the value is an integer times a power of two:
  rounded to 53 bits, ties to even. False otherwise. Eisel-Lemire leaves these
  undecided, as its truncated powers put them just below the exact product. }
function ExactBits(AMantissa: UInt64; AExp10: IntegerRAL; out ABits: UInt64): Boolean;
const
  cPow5: array[1..27] of UInt64 = (5, 25, 125, 625, 3125, 15625, 78125, 390625,
    1953125, 9765625, 48828125, 244140625, 1220703125, 6103515625, 30517578125,
    152587890625, 762939453125, 3814697265625, 19073486328125, 95367431640625,
    476837158203125, 2384185791015625, 11920928955078125, 59604644775390625,
    298023223876953125, 1490116119384765625, 7450580596923828125);
var
  vQuot, vRest, vHalf: UInt64;
  vShift, vExp2: IntegerRAL;
begin
  ABits := 0;
  vQuot := AMantissa div cPow5[-AExp10];
  Result := vQuot * cPow5[-AExp10] = AMantissa;
  if not Result then
    Exit;
  { AMantissa * 10^AExp10 = vQuot * 2^vExp2 }
  vExp2 := AExp10;
  vShift := 11 - LeadingZeros(vQuot);
  if vShift > 0 then
  begin
    vRest := vQuot and ((UInt64(1) shl vShift) - 1);
    vHalf := UInt64(1) shl (vShift - 1);
    vQuot := vQuot shr vShift;
    Inc(vExp2, vShift);
    if (vRest > vHalf) or ((vRest = vHalf) and ((vQuot and 1) <> 0)) then
    begin
      Inc(vQuot);
      if (vQuot shr 53) <> 0 then
      begin
        vQuot := vQuot shr 1;
        Inc(vExp2);
      end;
    end;
  end
  else
  begin
    vQuot := vQuot shl (-vShift);
    Inc(vExp2, vShift);
  end;
  { 2^52 <= vQuot < 2^53, well inside the normal range }
  ABits := (UInt64(vExp2 + 1075) shl 52) or (vQuot and UInt64($000FFFFFFFFFFFFF));
end;

/// Appends ACount digits at AText to a nonzero or empty AMantissa, 9 at a time in 32 bits.
procedure AddDigits(AText: PAnsiChar; ACount: IntegerRAL; var AMantissa: UInt64);
const
  cScale: array[1..9] of Cardinal = (10, 100, 1000, 10000, 100000, 1000000,
    10000000, 100000000, 1000000000);
var
  vChunk: Cardinal;
  vLen, vInt: IntegerRAL;
begin
  while ACount > 0 do
  begin
    vLen := ACount;
    if vLen > 9 then
      vLen := 9;
    vChunk := 0;
    vInt := vLen;
    { two digits a step: 528 = 11 * Ord('0') }
    while vInt >= 2 do
    begin
      vChunk := vChunk * 100 + Cardinal(Ord(AText[0]) * 10 + Ord(AText[1]) - 528);
      Inc(AText, 2);
      Dec(vInt, 2);
    end;
    if vInt > 0 then
    begin
      vChunk := vChunk * 10 + Cardinal(Ord(AText^) - Ord('0'));
      Inc(AText);
    end;
    if AMantissa = 0 then
      AMantissa := vChunk
    else
      AMantissa := AMantissa * cScale[vLen] + vChunk;
    Dec(ACount, vLen);
  end;
end;

/// True when a digit from 1 to 9 lies in AText .. AEnd - 1.
function HasNonZero(AText, AEnd: PAnsiChar): Boolean; inline;
begin
  Result := False;
  while AText < AEnd do
  begin
    if (AText^ >= '1') and (AText^ <= '9') then
    begin
      Result := True;
      Exit;
    end;
    Inc(AText);
  end;
end;

function RALParseDouble(AText: PAnsiChar; ALength: IntegerRAL;
  out AValue: Double): TRALDoubleParse;
const
  cExpCap = 1000000000000000;
var
  vEnd, vIntStart, vIntEnd, vFracStart, vFracEnd, vFirst: PAnsiChar;
  vNeg, vExpNeg, vTrunc: Boolean;
  vMant, vBits, vBits2: UInt64;
  vCount, vTake, vKept, vExp10, vSmall: IntegerRAL;
  vExp, vQ: Int64;
  vLemire: TRALLemire;
begin
  AValue := 0;
  Result := rdpInvalid;
  if (AText = nil) or (ALength <= 0) then
    Exit;
  vEnd := AText + ALength;
  vNeg := AText^ = '-';
  if vNeg or (AText^ = '+') then
    Inc(AText);
  vIntStart := AText;
  while (AText < vEnd) and (Byte(Ord(AText^) - Ord('0')) <= 9) do
    Inc(AText);
  vIntEnd := AText;
  vFracStart := AText;
  if (AText < vEnd) and (AText^ = '.') then
  begin
    Inc(AText);
    vFracStart := AText;
    while (AText < vEnd) and (Byte(Ord(AText^) - Ord('0')) <= 9) do
      Inc(AText);
  end;
  vFracEnd := AText;
  if (vIntEnd = vIntStart) and (vFracEnd = vFracStart) then
    Exit;
  vExp := 0;
  if (AText < vEnd) and ((AText^ = 'e') or (AText^ = 'E')) then
  begin
    Inc(AText);
    vExpNeg := (AText < vEnd) and (AText^ = '-');
    if (AText < vEnd) and ((AText^ = '-') or (AText^ = '+')) then
      Inc(AText);
    if (AText >= vEnd) or (AText^ < '0') or (AText^ > '9') then
      Exit;
    vSmall := 0;
    while (AText < vEnd) and (Byte(Ord(AText^) - Ord('0')) <= 9) and
      (vSmall < 100000000) do
    begin
      vSmall := vSmall * 10 + (Ord(AText^) - Ord('0'));
      Inc(AText);
    end;
    { past 10^8 only an exponent against as many digits still matters }
    vExp := vSmall;
    while (AText < vEnd) and (Byte(Ord(AText^) - Ord('0')) <= 9) do
    begin
      if vExp < cExpCap then
        vExp := vExp * 10 + (Ord(AText^) - Ord('0'));
      Inc(AText);
    end;
    if vExpNeg then
      vExp := -vExp;
  end;
  if AText <> vEnd then
    Exit;
  Result := rdpNumber;
  { the first 19 significant digits: value = vMant * 10^vExp10, more when
    vTrunc }
  vMant := 0;
  vFirst := vIntStart;
  while (vFirst < vIntEnd) and (vFirst^ = '0') do
    Inc(vFirst);
  vCount := IntegerRAL(vIntEnd - vFirst);
  if vCount >= 19 then
  begin
    AddDigits(vFirst, 19, vMant);
    vKept := 19;
    vExp10 := vCount - 19;
    vTrunc := HasNonZero(vFirst + 19, vFracEnd);
  end
  else
  begin
    if vCount = 0 then
    begin
      vFirst := vFracStart;
      while (vFirst < vFracEnd) and (vFirst^ = '0') do
        Inc(vFirst);
    end
    else
    begin
      AddDigits(vFirst, vCount, vMant);
      vFirst := vFracStart;
    end;
    vTake := IntegerRAL(vFracEnd - vFirst);
    if vTake > 19 - vCount then
      vTake := 19 - vCount;
    AddDigits(vFirst, vTake, vMant);
    vKept := vCount + vTake;
    vExp10 := -IntegerRAL(vFirst - vFracStart) - vTake;
    vTrunc := HasNonZero(vFirst + vTake, vFracEnd);
  end;
  vQ := vExp10 + vExp;
  if (vMant = 0) or (vQ + vKept <= -324) then
    { below 10^-324: nearer zero than 2^-1074 }
    vBits := 0
  else if vQ + vKept > 309 then
  begin
    { 10^309 or more }
    Result := rdpOverflow;
    Exit;
  end
  else if (vQ = 0) and (vMant <= UInt64(1) shl 53) then
  begin
    { an integer a double holds exactly }
    AValue := Int64(vMant);
    if vNeg then
      AValue := -AValue;
    Exit;
  end
  else
  begin
    vLemire := EiselLemire(vMant, IntegerRAL(vQ), vBits);
    { digits beyond the 19th: the value lies between vMant and vMant + 1 }
    if vTrunc and (vLemire <> rlUndecided) and
       ((EiselLemire(vMant + 1, IntegerRAL(vQ), vBits2) <> vLemire) or (vBits2 <> vBits)) then
      vLemire := rlUndecided;
    if (vLemire = rlUndecided) and (not vTrunc) and (vQ < 0) and (vQ >= -27) and
       ExactBits(vMant, IntegerRAL(vQ), vBits) then
      vLemire := rlBits;
    if vLemire = rlUndecided then
      if SlowBits(vIntStart, vFracEnd, vExp, vBits) then
        vLemire := rlBits
      else
        vLemire := rlOverflow;
    if vLemire = rlOverflow then
    begin
      Result := rdpOverflow;
      Exit;
    end;
  end;
  if vNeg then
    vBits := vBits or UInt64($8000000000000000);
  Move(vBits, AValue, SizeOf(AValue));
end;

function RALParseDouble(const AText: StringRAL; out AValue: Double): TRALDoubleParse;
begin
  Result := RALParseDouble(PAnsiChar(Pointer(AText)), Length(AText), AValue);
end;

initialization
  BuildPowers;

end.
