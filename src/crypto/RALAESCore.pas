{ The AES block cipher (FIPS-197) under the body cipher (RALCriptoAES), AES-GCM
  (RALAESGCM) and the PKCS#12 writer (RALX509), in constant time on every path:
  AES-NI where the processor has it and the compiler takes x86 assembler
  (Delphi Win32 and Win64, FPC i386 and x86_64), chosen at run time by CPUID;
  elsewhere a bitsliced Pascal AES after BearSSL's aes_ct, which indexes no
  table and branches on nothing secret, so a process sharing the CPU cache
  learns nothing by timing it. Every path gives the bytes of standard AES, the
  same as OpenSSL, Java, Go or Python, on every platform and bitness. }
unit RALAESCore;

{$I ..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
  {$ASMMODE INTEL}
{$ELSE}
  {$POINTERMATH ON}
{$ENDIF}
{ ciphers wrap around: no overflow or range checks }
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  RALTypes;

type
  { An expanded AES key, ready for every path. Filled by RALAESExpandKey or
    RALAESKeyFromRounds; a plain record, so it is copied by assignment. Wipe it
    with RALAESWipe when done. }
  TRALAESKey = record
    /// Rounds: 10, 12 or 14; 0 for no key.
    Rounds: IntegerRAL;
    /// The round keys, 16 bytes each, in FIPS-197 order.
    EncKeys: array[0..239] of Byte;
    /// The round keys of the equivalent inverse cipher, the last one first (AES-NI).
    DecKeys: array[0..239] of Byte;
    /// The round keys in the bitsliced form of the Pascal path, 8 words each.
    Sliced: array[0..119] of Cardinal;
  end;

{ AES block encryption in CBC: ABlocks blocks of AInput into AOutput (the same
  buffer is fine). AIV holds the chain: the IV on the first call, the last
  ciphertext block on return, so successive calls continue one message. }
procedure RALAESEncryptCBC(const AKey: TRALAESKey; AIV, AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{ AES block decryption in CBC: as RALAESEncryptCBC, AIV holding the chain (the
  last ciphertext block on return). In place is fine. }
procedure RALAESDecryptCBC(const AKey: TRALAESKey; AIV, AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{ CTR with the 32-bit big-endian counter in the last four bytes of ACounter,
  as GCM counts (NIST SP 800-38D inc32): ALength bytes of AInput are xored with
  the key stream into AOutput (in place is fine). ALength needs not be a
  multiple of 16; ACounter is left on the counter after the last block used. }
procedure RALAESCTR32(const AKey: TRALAESKey; ACounter, AInput, AOutput: PByte;
  ALength: IntegerRAL);
/// AES decryption of ABlocks independent blocks (ECB); in place is fine.
procedure RALAESDecryptECB(const AKey: TRALAESKey; AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
/// AES encryption of ABlocks independent blocks (ECB); in place is fine.
procedure RALAESEncryptECB(const AKey: TRALAESKey; AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{ Expands a 16, 24 or 32-byte AES key (AES-128, 192, 256) at AKey into
  AExpanded. Answers False, AExpanded empty, for another size. }
function RALAESExpandKey(AKey: PByte; AKeySize: IntegerRAL;
  out AExpanded: TRALAESKey): Boolean;
/// True when the blocks go through AES-NI (present and RALAESAllowHardware).
function RALAESHardware: Boolean;
{ AExpanded from round keys already expanded: ARounds + 1 keys of 16 bytes at
  ARoundKeys, in FIPS-197 order. }
procedure RALAESKeyFromRounds(ARoundKeys: PByte; ARounds: IntegerRAL;
  out AExpanded: TRALAESKey);
{ The AES S-box applied to each byte of AWord, in constant time (no table):
  the SubWord of the key schedule. }
function RALAESSubWord(AWord: Cardinal): Cardinal;
/// Zeroes an expanded key.
procedure RALAESWipe(var AKey: TRALAESKey);

var
  { False sends every block through the bitsliced Pascal path even where
    AES-NI exists: for tests and benchmarks, process-wide. Both paths give the
    same bytes. }
  RALAESAllowHardware: Boolean = True;

implementation

type
  /// Two blocks in bitsliced form: word I holds bit I of each of their 32 bytes.
  TRALAESState = array[0..7] of Cardinal;

var
  /// The processor has AES-NI (and the compiler can emit it).
  gHasAESNI: Boolean = False;

{ ---------- bytes and words ---------- }

/// Four bytes at AP as a little-endian word, whatever the platform.
function LoadLE(AP: PByte): Cardinal; inline;
begin
  Result := Cardinal(AP[0]) or (Cardinal(AP[1]) shl 8) or
    (Cardinal(AP[2]) shl 16) or (Cardinal(AP[3]) shl 24);
end;

/// AValue as four little-endian bytes at AP.
procedure StoreLE(AP: PByte; AValue: Cardinal); inline;
begin
  AP[0] := Byte(AValue);
  AP[1] := Byte(AValue shr 8);
  AP[2] := Byte(AValue shr 16);
  AP[3] := Byte(AValue shr 24);
end;

/// Bytes AA xor AB into ADest (any may be the same buffer).
procedure XorBytes(ADest, AA, AB: PByte; ACount: IntegerRAL);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to ACount - 1 do
    ADest[vInt] := AA[vInt] xor AB[vInt];
end;

{ ---------- the bitsliced Pascal path (after BearSSL's aes_ct) ---------- }

/// Swaps the AHigh bits of AX with the ALow bits of AY, AShift apart.
procedure SwapBits(var AX, AY: Cardinal; ALow, AHigh: Cardinal; AShift: Byte); inline;
var
  vA, vB: Cardinal;
begin
  vA := AX;
  vB := AY;
  AX := (vA and ALow) or ((vB and ALow) shl AShift);
  AY := ((vA and AHigh) shr AShift) or (vB and AHigh);
end;

{ Moves two blocks (words 0, 2, 4, 6 and 1, 3, 5, 7) into the bitsliced form
  and back: the transform is its own inverse. }
procedure Ortho(var AQ: TRALAESState);
begin
  SwapBits(AQ[0], AQ[1], $55555555, $AAAAAAAA, 1);
  SwapBits(AQ[2], AQ[3], $55555555, $AAAAAAAA, 1);
  SwapBits(AQ[4], AQ[5], $55555555, $AAAAAAAA, 1);
  SwapBits(AQ[6], AQ[7], $55555555, $AAAAAAAA, 1);

  SwapBits(AQ[0], AQ[2], $33333333, $CCCCCCCC, 2);
  SwapBits(AQ[1], AQ[3], $33333333, $CCCCCCCC, 2);
  SwapBits(AQ[4], AQ[6], $33333333, $CCCCCCCC, 2);
  SwapBits(AQ[5], AQ[7], $33333333, $CCCCCCCC, 2);

  SwapBits(AQ[0], AQ[4], $0F0F0F0F, $F0F0F0F0, 4);
  SwapBits(AQ[1], AQ[5], $0F0F0F0F, $F0F0F0F0, 4);
  SwapBits(AQ[2], AQ[6], $0F0F0F0F, $F0F0F0F0, 4);
  SwapBits(AQ[3], AQ[7], $0F0F0F0F, $F0F0F0F0, 4);
end;

{ The S-box on the 32 bytes at once: the circuit of Boyar and Peralta ("A new
  combinational logic minimization technique with applications to
  cryptology"), x0 the high bit. }
procedure SBox(var AQ: TRALAESState);
var
  x0, x1, x2, x3, x4, x5, x6, x7: Cardinal;
  y1, y2, y3, y4, y5, y6, y7, y8, y9, y10, y11, y12, y13, y14, y15, y16,
  y17, y18, y19, y20, y21: Cardinal;
  z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15,
  z16, z17: Cardinal;
  t0, t1, t2, t3, t4, t5, t6, t7, t8, t9, t10, t11, t12, t13, t14, t15,
  t16, t17, t18, t19, t20, t21, t22, t23, t24, t25, t26, t27, t28, t29,
  t30, t31, t32, t33, t34, t35, t36, t37, t38, t39, t40, t41, t42, t43,
  t44, t45, t46, t47, t48, t49, t50, t51, t52, t53, t54, t55, t56, t57,
  t58, t59, t60, t61, t62, t63, t64, t65, t66, t67: Cardinal;
  s0, s1, s2, s3, s4, s5, s6, s7: Cardinal;
begin
  x0 := AQ[7];
  x1 := AQ[6];
  x2 := AQ[5];
  x3 := AQ[4];
  x4 := AQ[3];
  x5 := AQ[2];
  x6 := AQ[1];
  x7 := AQ[0];

  { top linear transformation }
  y14 := x3 xor x5;
  y13 := x0 xor x6;
  y9 := x0 xor x3;
  y8 := x0 xor x5;
  t0 := x1 xor x2;
  y1 := t0 xor x7;
  y4 := y1 xor x3;
  y12 := y13 xor y14;
  y2 := y1 xor x0;
  y5 := y1 xor x6;
  y3 := y5 xor y8;
  t1 := x4 xor y12;
  y15 := t1 xor x5;
  y20 := t1 xor x1;
  y6 := y15 xor x7;
  y10 := y15 xor t0;
  y11 := y20 xor y9;
  y7 := x7 xor y11;
  y17 := y10 xor y11;
  y19 := y10 xor y8;
  y16 := t0 xor y11;
  y21 := y13 xor y16;
  y18 := x0 xor y16;

  { non-linear section }
  t2 := y12 and y15;
  t3 := y3 and y6;
  t4 := t3 xor t2;
  t5 := y4 and x7;
  t6 := t5 xor t2;
  t7 := y13 and y16;
  t8 := y5 and y1;
  t9 := t8 xor t7;
  t10 := y2 and y7;
  t11 := t10 xor t7;
  t12 := y9 and y11;
  t13 := y14 and y17;
  t14 := t13 xor t12;
  t15 := y8 and y10;
  t16 := t15 xor t12;
  t17 := t4 xor t14;
  t18 := t6 xor t16;
  t19 := t9 xor t14;
  t20 := t11 xor t16;
  t21 := t17 xor y20;
  t22 := t18 xor y19;
  t23 := t19 xor y21;
  t24 := t20 xor y18;

  t25 := t21 xor t22;
  t26 := t21 and t23;
  t27 := t24 xor t26;
  t28 := t25 and t27;
  t29 := t28 xor t22;
  t30 := t23 xor t24;
  t31 := t22 xor t26;
  t32 := t31 and t30;
  t33 := t32 xor t24;
  t34 := t23 xor t33;
  t35 := t27 xor t33;
  t36 := t24 and t35;
  t37 := t36 xor t34;
  t38 := t27 xor t36;
  t39 := t29 and t38;
  t40 := t25 xor t39;

  t41 := t40 xor t37;
  t42 := t29 xor t33;
  t43 := t29 xor t40;
  t44 := t33 xor t37;
  t45 := t42 xor t41;
  z0 := t44 and y15;
  z1 := t37 and y6;
  z2 := t33 and x7;
  z3 := t43 and y16;
  z4 := t40 and y1;
  z5 := t29 and y7;
  z6 := t42 and y11;
  z7 := t45 and y17;
  z8 := t41 and y10;
  z9 := t44 and y12;
  z10 := t37 and y3;
  z11 := t33 and y4;
  z12 := t43 and y13;
  z13 := t40 and y5;
  z14 := t29 and y2;
  z15 := t42 and y9;
  z16 := t45 and y14;
  z17 := t41 and y8;

  { bottom linear transformation }
  t46 := z15 xor z16;
  t47 := z10 xor z11;
  t48 := z5 xor z13;
  t49 := z9 xor z10;
  t50 := z2 xor z12;
  t51 := z2 xor z5;
  t52 := z7 xor z8;
  t53 := z0 xor z3;
  t54 := z6 xor z7;
  t55 := z16 xor z17;
  t56 := z12 xor t48;
  t57 := t50 xor t53;
  t58 := z4 xor t46;
  t59 := z3 xor t54;
  t60 := t46 xor t57;
  t61 := z14 xor t57;
  t62 := t52 xor t58;
  t63 := t49 xor t58;
  t64 := z4 xor t59;
  t65 := t61 xor t62;
  t66 := z1 xor t63;
  s0 := t59 xor t63;
  s6 := t56 xor (not t62);
  s7 := t48 xor (not t60);
  t67 := t64 xor t65;
  s3 := t53 xor t66;
  s4 := t51 xor t66;
  s5 := t47 xor t65;
  s1 := t64 xor (not s3);
  s2 := t55 xor (not t67);

  AQ[7] := s0;
  AQ[6] := s1;
  AQ[5] := s2;
  AQ[4] := s3;
  AQ[3] := s4;
  AQ[2] := s5;
  AQ[1] := s6;
  AQ[0] := s7;
end;

{ The inverse affine map around the S-box: InvSBox(x) = B(SBox(B(x xor 63)) xor
  63), B the inverse of the S-box's affine map. }
procedure InvAffine(var AQ: TRALAESState);
var
  q0, q1, q2, q3, q4, q5, q6, q7: Cardinal;
begin
  q0 := not AQ[0];
  q1 := not AQ[1];
  q2 := AQ[2];
  q3 := AQ[3];
  q4 := AQ[4];
  q5 := not AQ[5];
  q6 := not AQ[6];
  q7 := AQ[7];
  AQ[7] := q1 xor q4 xor q6;
  AQ[6] := q0 xor q3 xor q5;
  AQ[5] := q7 xor q2 xor q4;
  AQ[4] := q6 xor q1 xor q3;
  AQ[3] := q5 xor q0 xor q2;
  AQ[2] := q4 xor q7 xor q1;
  AQ[1] := q3 xor q6 xor q0;
  AQ[0] := q2 xor q5 xor q7;
end;

/// The inverse S-box on the 32 bytes at once.
procedure InvSBox(var AQ: TRALAESState);
begin
  InvAffine(AQ);
  SBox(AQ);
  InvAffine(AQ);
end;

/// Xors the round key at AKey (8 words) into the state.
procedure AddRoundKey(var AQ: TRALAESState; AKey: PCardinal);
begin
  AQ[0] := AQ[0] xor AKey[0];
  AQ[1] := AQ[1] xor AKey[1];
  AQ[2] := AQ[2] xor AKey[2];
  AQ[3] := AQ[3] xor AKey[3];
  AQ[4] := AQ[4] xor AKey[4];
  AQ[5] := AQ[5] xor AKey[5];
  AQ[6] := AQ[6] xor AKey[6];
  AQ[7] := AQ[7] xor AKey[7];
end;

/// ShiftRows, in the bitsliced form.
procedure ShiftRows(var AQ: TRALAESState);
var
  vInt: IntegerRAL;
  vX: Cardinal;
begin
  for vInt := 0 to 7 do
  begin
    vX := AQ[vInt];
    AQ[vInt] := (vX and $000000FF) or
      ((vX and $0000FC00) shr 2) or ((vX and $00000300) shl 6) or
      ((vX and $00F00000) shr 4) or ((vX and $000F0000) shl 4) or
      ((vX and $C0000000) shr 6) or ((vX and $3F000000) shl 2);
  end;
end;

/// InvShiftRows, in the bitsliced form.
procedure InvShiftRows(var AQ: TRALAESState);
var
  vInt: IntegerRAL;
  vX: Cardinal;
begin
  for vInt := 0 to 7 do
  begin
    vX := AQ[vInt];
    AQ[vInt] := (vX and $000000FF) or
      ((vX and $00003F00) shl 2) or ((vX and $0000C000) shr 6) or
      ((vX and $000F0000) shl 4) or ((vX and $00F00000) shr 4) or
      ((vX and $03000000) shl 6) or ((vX and $FC000000) shr 2);
  end;
end;

/// AValue rotated by 16 bits.
function Rot16(AValue: Cardinal): Cardinal; inline;
begin
  Result := (AValue shl 16) or (AValue shr 16);
end;

/// MixColumns, in the bitsliced form.
procedure MixColumns(var AQ: TRALAESState);
var
  q0, q1, q2, q3, q4, q5, q6, q7: Cardinal;
  r0, r1, r2, r3, r4, r5, r6, r7: Cardinal;
begin
  q0 := AQ[0];
  q1 := AQ[1];
  q2 := AQ[2];
  q3 := AQ[3];
  q4 := AQ[4];
  q5 := AQ[5];
  q6 := AQ[6];
  q7 := AQ[7];
  r0 := (q0 shr 8) or (q0 shl 24);
  r1 := (q1 shr 8) or (q1 shl 24);
  r2 := (q2 shr 8) or (q2 shl 24);
  r3 := (q3 shr 8) or (q3 shl 24);
  r4 := (q4 shr 8) or (q4 shl 24);
  r5 := (q5 shr 8) or (q5 shl 24);
  r6 := (q6 shr 8) or (q6 shl 24);
  r7 := (q7 shr 8) or (q7 shl 24);

  AQ[0] := q7 xor r7 xor r0 xor Rot16(q0 xor r0);
  AQ[1] := q0 xor r0 xor q7 xor r7 xor r1 xor Rot16(q1 xor r1);
  AQ[2] := q1 xor r1 xor r2 xor Rot16(q2 xor r2);
  AQ[3] := q2 xor r2 xor q7 xor r7 xor r3 xor Rot16(q3 xor r3);
  AQ[4] := q3 xor r3 xor q7 xor r7 xor r4 xor Rot16(q4 xor r4);
  AQ[5] := q4 xor r4 xor r5 xor Rot16(q5 xor r5);
  AQ[6] := q5 xor r5 xor r6 xor Rot16(q6 xor r6);
  AQ[7] := q6 xor r6 xor r7 xor Rot16(q7 xor r7);
end;

/// InvMixColumns, in the bitsliced form.
procedure InvMixColumns(var AQ: TRALAESState);
var
  q0, q1, q2, q3, q4, q5, q6, q7: Cardinal;
  r0, r1, r2, r3, r4, r5, r6, r7: Cardinal;
begin
  q0 := AQ[0];
  q1 := AQ[1];
  q2 := AQ[2];
  q3 := AQ[3];
  q4 := AQ[4];
  q5 := AQ[5];
  q6 := AQ[6];
  q7 := AQ[7];
  r0 := (q0 shr 8) or (q0 shl 24);
  r1 := (q1 shr 8) or (q1 shl 24);
  r2 := (q2 shr 8) or (q2 shl 24);
  r3 := (q3 shr 8) or (q3 shl 24);
  r4 := (q4 shr 8) or (q4 shl 24);
  r5 := (q5 shr 8) or (q5 shl 24);
  r6 := (q6 shr 8) or (q6 shl 24);
  r7 := (q7 shr 8) or (q7 shl 24);

  AQ[0] := q5 xor q6 xor q7 xor r0 xor r5 xor r7 xor
    Rot16(q0 xor q5 xor q6 xor r0 xor r5);
  AQ[1] := q0 xor q5 xor r0 xor r1 xor r5 xor r6 xor r7 xor
    Rot16(q1 xor q5 xor q7 xor r1 xor r5 xor r6);
  AQ[2] := q0 xor q1 xor q6 xor r1 xor r2 xor r6 xor r7 xor
    Rot16(q0 xor q2 xor q6 xor r2 xor r6 xor r7);
  AQ[3] := q0 xor q1 xor q2 xor q5 xor q6 xor r0 xor r2 xor r3 xor r5 xor
    Rot16(q0 xor q1 xor q3 xor q5 xor q6 xor q7 xor r0 xor r3 xor r5 xor r7);
  AQ[4] := q1 xor q2 xor q3 xor q5 xor r1 xor r3 xor r4 xor r5 xor r6 xor r7 xor
    Rot16(q1 xor q2 xor q4 xor q5 xor q7 xor r1 xor r4 xor r5 xor r6);
  AQ[5] := q2 xor q3 xor q4 xor q6 xor r2 xor r4 xor r5 xor r6 xor r7 xor
    Rot16(q2 xor q3 xor q5 xor q6 xor r2 xor r5 xor r6 xor r7);
  AQ[6] := q3 xor q4 xor q5 xor q7 xor r3 xor r5 xor r6 xor r7 xor
    Rot16(q3 xor q4 xor q6 xor q7 xor r3 xor r6 xor r7);
  AQ[7] := q4 xor q5 xor q6 xor r4 xor r6 xor r7 xor
    Rot16(q4 xor q5 xor q7 xor r4 xor r7);
end;

/// The rounds of encryption over the two blocks of AQ.
procedure SlicedEncrypt(const AKey: TRALAESKey; var AQ: TRALAESState);
var
  vRound: IntegerRAL;
begin
  AddRoundKey(AQ, @AKey.Sliced[0]);
  for vRound := 1 to AKey.Rounds - 1 do
  begin
    SBox(AQ);
    ShiftRows(AQ);
    MixColumns(AQ);
    AddRoundKey(AQ, @AKey.Sliced[vRound * 8]);
  end;
  SBox(AQ);
  ShiftRows(AQ);
  AddRoundKey(AQ, @AKey.Sliced[AKey.Rounds * 8]);
end;

/// The rounds of decryption over the two blocks of AQ.
procedure SlicedDecrypt(const AKey: TRALAESKey; var AQ: TRALAESState);
var
  vRound: IntegerRAL;
begin
  AddRoundKey(AQ, @AKey.Sliced[AKey.Rounds * 8]);
  for vRound := AKey.Rounds - 1 downto 1 do
  begin
    InvShiftRows(AQ);
    InvSBox(AQ);
    AddRoundKey(AQ, @AKey.Sliced[vRound * 8]);
    InvMixColumns(AQ);
  end;
  InvShiftRows(AQ);
  InvSBox(AQ);
  AddRoundKey(AQ, @AKey.Sliced[0]);
end;

/// Blocks AA and AB (nil: zeros) into the bitsliced form.
procedure LoadBlocks(var AQ: TRALAESState; AA, AB: PByte);
begin
  AQ[0] := LoadLE(AA);
  AQ[2] := LoadLE(AA + 4);
  AQ[4] := LoadLE(AA + 8);
  AQ[6] := LoadLE(AA + 12);
  if AB <> nil then
  begin
    AQ[1] := LoadLE(AB);
    AQ[3] := LoadLE(AB + 4);
    AQ[5] := LoadLE(AB + 8);
    AQ[7] := LoadLE(AB + 12);
  end
  else
  begin
    AQ[1] := 0;
    AQ[3] := 0;
    AQ[5] := 0;
    AQ[7] := 0;
  end;
  Ortho(AQ);
end;

/// The two blocks of AQ out of the bitsliced form into AA and AB (nil: dropped).
procedure StoreBlocks(var AQ: TRALAESState; AA, AB: PByte);
begin
  Ortho(AQ);
  StoreLE(AA, AQ[0]);
  StoreLE(AA + 4, AQ[2]);
  StoreLE(AA + 8, AQ[4]);
  StoreLE(AA + 12, AQ[6]);
  if AB <> nil then
  begin
    StoreLE(AB, AQ[1]);
    StoreLE(AB + 4, AQ[3]);
    StoreLE(AB + 8, AQ[5]);
    StoreLE(AB + 12, AQ[7]);
  end;
end;

/// ECB encryption on the Pascal path, two blocks at a time.
procedure SlicedEncryptECB(const AKey: TRALAESKey; AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
var
  vQ: TRALAESState;
begin
  while ABlocks >= 2 do
  begin
    LoadBlocks(vQ, AInput, AInput + 16);
    SlicedEncrypt(AKey, vQ);
    StoreBlocks(vQ, AOutput, AOutput + 16);
    Inc(AInput, 32);
    Inc(AOutput, 32);
    Dec(ABlocks, 2);
  end;
  if ABlocks > 0 then
  begin
    LoadBlocks(vQ, AInput, nil);
    SlicedEncrypt(AKey, vQ);
    StoreBlocks(vQ, AOutput, nil);
  end;
  FillChar(vQ, SizeOf(vQ), 0);
end;

/// ECB decryption on the Pascal path, two blocks at a time.
procedure SlicedDecryptECB(const AKey: TRALAESKey; AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
var
  vQ: TRALAESState;
begin
  while ABlocks >= 2 do
  begin
    LoadBlocks(vQ, AInput, AInput + 16);
    SlicedDecrypt(AKey, vQ);
    StoreBlocks(vQ, AOutput, AOutput + 16);
    Inc(AInput, 32);
    Inc(AOutput, 32);
    Dec(ABlocks, 2);
  end;
  if ABlocks > 0 then
  begin
    LoadBlocks(vQ, AInput, nil);
    SlicedDecrypt(AKey, vQ);
    StoreBlocks(vQ, AOutput, nil);
  end;
  FillChar(vQ, SizeOf(vQ), 0);
end;

/// CBC encryption on the Pascal path: a block at a time, as the chain asks.
procedure SlicedEncryptCBC(const AKey: TRALAESKey; AIV, AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
var
  vQ: TRALAESState;
  vBlock: array[0..15] of Byte;
begin
  while ABlocks > 0 do
  begin
    XorBytes(@vBlock[0], AInput, AIV, 16);
    LoadBlocks(vQ, @vBlock[0], nil);
    SlicedEncrypt(AKey, vQ);
    StoreBlocks(vQ, AOutput, nil);
    Move(AOutput^, AIV^, 16);
    Inc(AInput, 16);
    Inc(AOutput, 16);
    Dec(ABlocks);
  end;
  FillChar(vQ, SizeOf(vQ), 0);
  FillChar(vBlock, SizeOf(vBlock), 0);
end;

/// CBC decryption on the Pascal path, two blocks at a time.
procedure SlicedDecryptCBC(const AKey: TRALAESKey; AIV, AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
var
  vQ: TRALAESState;
  vCipher: array[0..31] of Byte;
  vCount: IntegerRAL;
begin
  while ABlocks > 0 do
  begin
    vCount := 2;
    if ABlocks < 2 then
      vCount := 1;
    { the ciphertext is the chain of what follows: kept before an in-place
      output overwrites it }
    Move(AInput^, vCipher[0], 16 * vCount);
    if vCount = 2 then
      LoadBlocks(vQ, @vCipher[0], @vCipher[16])
    else
      LoadBlocks(vQ, @vCipher[0], nil);
    SlicedDecrypt(AKey, vQ);
    if vCount = 2 then
    begin
      StoreBlocks(vQ, AOutput, AOutput + 16);
      XorBytes(AOutput, AOutput, AIV, 16);
      XorBytes(AOutput + 16, AOutput + 16, @vCipher[0], 16);
    end
    else
    begin
      StoreBlocks(vQ, AOutput, nil);
      XorBytes(AOutput, AOutput, AIV, 16);
    end;
    Move(vCipher[16 * (vCount - 1)], AIV^, 16);
    Inc(AInput, 16 * vCount);
    Inc(AOutput, 16 * vCount);
    Dec(ABlocks, vCount);
  end;
  FillChar(vQ, SizeOf(vQ), 0);
end;

{ ---------- AES-NI ---------- }

{$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
type
  { What the assembler routines read, through one pointer: the same field
    order on every ABI, NativeInt-sized fields }
  TRALAESJob = record
    /// Round keys: EncKeys or DecKeys.
    Keys: PByte;
    /// The blocks to read.
    Input: PByte;
    /// Where the result goes.
    Output: PByte;
    /// The CBC chain (16 bytes), read and written back.
    IV: PByte;
    /// Blocks to process.
    Blocks: NativeInt;
    /// AES rounds.
    Rounds: NativeInt;
  end;
  PRALAESJob = ^TRALAESJob;

{ The AES instructions are written as bytes ($66 $0F $38 $DC..$DF ModRM), which
  every assembler of the floor takes: aesenc/aesenclast/aesdec/aesdeclast
  xmmN, xmm4 with ModRM C4, CC, D4, DC for N = 0..3. Only xmm0..xmm5 and
  registers volatile on every ABI are used, so nothing has to be saved on
  Win64 or System V. }

{$IFDEF RALAsmX86}
/// CPUID leaf 1, ECX bit 25: AES-NI.
function CPUHasAESNI: Boolean; {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  push   ebx
  mov    eax, 1
  cpuid
  xor    eax, eax
  test   ecx, $02000000
  setnz  al
  pop    ebx
end;

/// ECB encryption, four blocks at a time.
procedure NIEncryptECB(AJob: PRALAESJob); {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  push   ebx
  push   esi
  push   edi
  mov    esi, [eax + 4]
  mov    edi, [eax + 8]
  mov    ecx, [eax + 16]
  mov    edx, [eax + 20]
  mov    eax, [eax]
  shl    edx, 4
  add    edx, eax
@Quad:
  cmp    ecx, 4
  jb     @Tail
  movdqu xmm4, [eax]
  movdqu xmm0, [esi]
  movdqu xmm1, [esi + 16]
  movdqu xmm2, [esi + 32]
  movdqu xmm3, [esi + 48]
  pxor   xmm0, xmm4
  pxor   xmm1, xmm4
  pxor   xmm2, xmm4
  pxor   xmm3, xmm4
  lea    ebx, [eax + 16]
@QuadRound:
  movdqu xmm4, [ebx]
  db     $66, $0F, $38, $DC, $C4
  db     $66, $0F, $38, $DC, $CC
  db     $66, $0F, $38, $DC, $D4
  db     $66, $0F, $38, $DC, $DC
  add    ebx, 16
  cmp    ebx, edx
  jb     @QuadRound
  movdqu xmm4, [edx]
  db     $66, $0F, $38, $DD, $C4
  db     $66, $0F, $38, $DD, $CC
  db     $66, $0F, $38, $DD, $D4
  db     $66, $0F, $38, $DD, $DC
  movdqu [edi], xmm0
  movdqu [edi + 16], xmm1
  movdqu [edi + 32], xmm2
  movdqu [edi + 48], xmm3
  add    esi, 64
  add    edi, 64
  sub    ecx, 4
  jmp    @Quad
@Tail:
  test   ecx, ecx
  jz     @Done
@One:
  movdqu xmm4, [eax]
  movdqu xmm0, [esi]
  pxor   xmm0, xmm4
  lea    ebx, [eax + 16]
@OneRound:
  movdqu xmm4, [ebx]
  db     $66, $0F, $38, $DC, $C4
  add    ebx, 16
  cmp    ebx, edx
  jb     @OneRound
  movdqu xmm4, [edx]
  db     $66, $0F, $38, $DD, $C4
  movdqu [edi], xmm0
  add    esi, 16
  add    edi, 16
  dec    ecx
  jnz    @One
@Done:
  pop    edi
  pop    esi
  pop    ebx
end;

/// CBC encryption, a block at a time.
procedure NIEncryptCBC(AJob: PRALAESJob); {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  push   ebx
  push   esi
  push   edi
  push   ebp
  mov    esi, [eax + 4]
  mov    edi, [eax + 8]
  mov    ebp, [eax + 12]
  mov    ecx, [eax + 16]
  mov    edx, [eax + 20]
  mov    eax, [eax]
  shl    edx, 4
  add    edx, eax
  movdqu xmm0, [ebp]
  test   ecx, ecx
  jz     @Done
@One:
  movdqu xmm1, [esi]
  pxor   xmm0, xmm1
  movdqu xmm4, [eax]
  pxor   xmm0, xmm4
  lea    ebx, [eax + 16]
@OneRound:
  movdqu xmm4, [ebx]
  db     $66, $0F, $38, $DC, $C4
  add    ebx, 16
  cmp    ebx, edx
  jb     @OneRound
  movdqu xmm4, [edx]
  db     $66, $0F, $38, $DD, $C4
  movdqu [edi], xmm0
  add    esi, 16
  add    edi, 16
  dec    ecx
  jnz    @One
@Done:
  movdqu [ebp], xmm0
  pop    ebp
  pop    edi
  pop    esi
  pop    ebx
end;

/// CBC decryption, four blocks at a time; in place is fine.
procedure NIDecryptCBC(AJob: PRALAESJob); {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  push   ebx
  push   esi
  push   edi
  push   ebp
  mov    esi, [eax + 4]
  mov    edi, [eax + 8]
  mov    ebp, [eax + 12]
  mov    ecx, [eax + 16]
  mov    edx, [eax + 20]
  mov    eax, [eax]
  shl    edx, 4
  add    edx, eax
  movdqu xmm5, [ebp]
@Quad:
  cmp    ecx, 4
  jb     @Tail
  movdqu xmm4, [eax]
  movdqu xmm0, [esi]
  movdqu xmm1, [esi + 16]
  movdqu xmm2, [esi + 32]
  movdqu xmm3, [esi + 48]
  pxor   xmm0, xmm4
  pxor   xmm1, xmm4
  pxor   xmm2, xmm4
  pxor   xmm3, xmm4
  lea    ebx, [eax + 16]
@QuadRound:
  movdqu xmm4, [ebx]
  db     $66, $0F, $38, $DE, $C4
  db     $66, $0F, $38, $DE, $CC
  db     $66, $0F, $38, $DE, $D4
  db     $66, $0F, $38, $DE, $DC
  add    ebx, 16
  cmp    ebx, edx
  jb     @QuadRound
  movdqu xmm4, [edx]
  db     $66, $0F, $38, $DF, $C4
  db     $66, $0F, $38, $DF, $CC
  db     $66, $0F, $38, $DF, $D4
  db     $66, $0F, $38, $DF, $DC
  pxor   xmm0, xmm5
  movdqu xmm4, [esi]
  pxor   xmm1, xmm4
  movdqu xmm4, [esi + 16]
  pxor   xmm2, xmm4
  movdqu xmm4, [esi + 32]
  pxor   xmm3, xmm4
  movdqu xmm5, [esi + 48]
  movdqu [edi], xmm0
  movdqu [edi + 16], xmm1
  movdqu [edi + 32], xmm2
  movdqu [edi + 48], xmm3
  add    esi, 64
  add    edi, 64
  sub    ecx, 4
  jmp    @Quad
@Tail:
  test   ecx, ecx
  jz     @Done
@One:
  movdqu xmm0, [esi]
  movdqa xmm1, xmm0
  movdqu xmm4, [eax]
  pxor   xmm0, xmm4
  lea    ebx, [eax + 16]
@OneRound:
  movdqu xmm4, [ebx]
  db     $66, $0F, $38, $DE, $C4
  add    ebx, 16
  cmp    ebx, edx
  jb     @OneRound
  movdqu xmm4, [edx]
  db     $66, $0F, $38, $DF, $C4
  pxor   xmm0, xmm5
  movdqa xmm5, xmm1
  movdqu [edi], xmm0
  add    esi, 16
  add    edi, 16
  dec    ecx
  jnz    @One
@Done:
  movdqu [ebp], xmm5
  pop    ebp
  pop    edi
  pop    esi
  pop    ebx
end;
{$ENDIF}

{$IFDEF RALAsmX64}
/// CPUID leaf 1, ECX bit 25: AES-NI.
function CPUHasAESNI: Boolean; {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  {$IFNDEF FPC}.NOFRAME{$ENDIF}
  mov    r8, rbx
  mov    eax, 1
  cpuid
  xor    eax, eax
  test   ecx, $02000000
  setnz  al
  mov    rbx, r8
end;

/// ECB encryption, four blocks at a time.
procedure NIEncryptECB(AJob: PRALAESJob); {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  {$IFNDEF FPC}.NOFRAME{$ENDIF}
  {$IFDEF MSWINDOWS}
  mov    rax, rcx
  {$ELSE}
  mov    rax, rdi
  {$ENDIF}
  mov    r8, [rax + 8]
  mov    r9, [rax + 16]
  mov    rcx, [rax + 32]
  mov    rdx, [rax + 40]
  mov    rax, [rax]
  shl    rdx, 4
  add    rdx, rax
@Quad:
  cmp    rcx, 4
  jb     @Tail
  movdqu xmm4, [rax]
  movdqu xmm0, [r8]
  movdqu xmm1, [r8 + 16]
  movdqu xmm2, [r8 + 32]
  movdqu xmm3, [r8 + 48]
  pxor   xmm0, xmm4
  pxor   xmm1, xmm4
  pxor   xmm2, xmm4
  pxor   xmm3, xmm4
  lea    r10, [rax + 16]
@QuadRound:
  movdqu xmm4, [r10]
  db     $66, $0F, $38, $DC, $C4
  db     $66, $0F, $38, $DC, $CC
  db     $66, $0F, $38, $DC, $D4
  db     $66, $0F, $38, $DC, $DC
  add    r10, 16
  cmp    r10, rdx
  jb     @QuadRound
  movdqu xmm4, [rdx]
  db     $66, $0F, $38, $DD, $C4
  db     $66, $0F, $38, $DD, $CC
  db     $66, $0F, $38, $DD, $D4
  db     $66, $0F, $38, $DD, $DC
  movdqu [r9], xmm0
  movdqu [r9 + 16], xmm1
  movdqu [r9 + 32], xmm2
  movdqu [r9 + 48], xmm3
  add    r8, 64
  add    r9, 64
  sub    rcx, 4
  jmp    @Quad
@Tail:
  test   rcx, rcx
  jz     @Done
@One:
  movdqu xmm4, [rax]
  movdqu xmm0, [r8]
  pxor   xmm0, xmm4
  lea    r10, [rax + 16]
@OneRound:
  movdqu xmm4, [r10]
  db     $66, $0F, $38, $DC, $C4
  add    r10, 16
  cmp    r10, rdx
  jb     @OneRound
  movdqu xmm4, [rdx]
  db     $66, $0F, $38, $DD, $C4
  movdqu [r9], xmm0
  add    r8, 16
  add    r9, 16
  dec    rcx
  jnz    @One
@Done:
end;

/// CBC encryption, a block at a time.
procedure NIEncryptCBC(AJob: PRALAESJob); {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  {$IFNDEF FPC}.NOFRAME{$ENDIF}
  {$IFDEF MSWINDOWS}
  mov    rax, rcx
  {$ELSE}
  mov    rax, rdi
  {$ENDIF}
  mov    r8, [rax + 8]
  mov    r9, [rax + 16]
  mov    r11, [rax + 24]
  mov    rcx, [rax + 32]
  mov    rdx, [rax + 40]
  mov    rax, [rax]
  shl    rdx, 4
  add    rdx, rax
  movdqu xmm0, [r11]
  test   rcx, rcx
  jz     @Done
@One:
  movdqu xmm1, [r8]
  pxor   xmm0, xmm1
  movdqu xmm4, [rax]
  pxor   xmm0, xmm4
  lea    r10, [rax + 16]
@OneRound:
  movdqu xmm4, [r10]
  db     $66, $0F, $38, $DC, $C4
  add    r10, 16
  cmp    r10, rdx
  jb     @OneRound
  movdqu xmm4, [rdx]
  db     $66, $0F, $38, $DD, $C4
  movdqu [r9], xmm0
  add    r8, 16
  add    r9, 16
  dec    rcx
  jnz    @One
@Done:
  movdqu [r11], xmm0
end;

/// CBC decryption, four blocks at a time; in place is fine.
procedure NIDecryptCBC(AJob: PRALAESJob); {$IFDEF FPC}assembler; nostackframe;{$ENDIF}
asm
  {$IFNDEF FPC}.NOFRAME{$ENDIF}
  {$IFDEF MSWINDOWS}
  mov    rax, rcx
  {$ELSE}
  mov    rax, rdi
  {$ENDIF}
  mov    r8, [rax + 8]
  mov    r9, [rax + 16]
  mov    r11, [rax + 24]
  mov    rcx, [rax + 32]
  mov    rdx, [rax + 40]
  mov    rax, [rax]
  shl    rdx, 4
  add    rdx, rax
  movdqu xmm5, [r11]
@Quad:
  cmp    rcx, 4
  jb     @Tail
  movdqu xmm4, [rax]
  movdqu xmm0, [r8]
  movdqu xmm1, [r8 + 16]
  movdqu xmm2, [r8 + 32]
  movdqu xmm3, [r8 + 48]
  pxor   xmm0, xmm4
  pxor   xmm1, xmm4
  pxor   xmm2, xmm4
  pxor   xmm3, xmm4
  lea    r10, [rax + 16]
@QuadRound:
  movdqu xmm4, [r10]
  db     $66, $0F, $38, $DE, $C4
  db     $66, $0F, $38, $DE, $CC
  db     $66, $0F, $38, $DE, $D4
  db     $66, $0F, $38, $DE, $DC
  add    r10, 16
  cmp    r10, rdx
  jb     @QuadRound
  movdqu xmm4, [rdx]
  db     $66, $0F, $38, $DF, $C4
  db     $66, $0F, $38, $DF, $CC
  db     $66, $0F, $38, $DF, $D4
  db     $66, $0F, $38, $DF, $DC
  pxor   xmm0, xmm5
  movdqu xmm4, [r8]
  pxor   xmm1, xmm4
  movdqu xmm4, [r8 + 16]
  pxor   xmm2, xmm4
  movdqu xmm4, [r8 + 32]
  pxor   xmm3, xmm4
  movdqu xmm5, [r8 + 48]
  movdqu [r9], xmm0
  movdqu [r9 + 16], xmm1
  movdqu [r9 + 32], xmm2
  movdqu [r9 + 48], xmm3
  add    r8, 64
  add    r9, 64
  sub    rcx, 4
  jmp    @Quad
@Tail:
  test   rcx, rcx
  jz     @Done
@One:
  movdqu xmm0, [r8]
  movdqa xmm1, xmm0
  movdqu xmm4, [rax]
  pxor   xmm0, xmm4
  lea    r10, [rax + 16]
@OneRound:
  movdqu xmm4, [r10]
  db     $66, $0F, $38, $DE, $C4
  add    r10, 16
  cmp    r10, rdx
  jb     @OneRound
  movdqu xmm4, [rdx]
  db     $66, $0F, $38, $DF, $C4
  pxor   xmm0, xmm5
  movdqa xmm5, xmm1
  movdqu [r9], xmm0
  add    r8, 16
  add    r9, 16
  dec    rcx
  jnz    @One
@Done:
  movdqu [r11], xmm5
end;
{$ENDIF}

/// A job over AKey's round keys (AForDecrypt: DecKeys).
procedure FillJob(out AJob: TRALAESJob; const AKey: TRALAESKey;
  AForDecrypt: Boolean; AIV, AInput, AOutput: PByte; ABlocks: IntegerRAL);
begin
  if AForDecrypt then
    AJob.Keys := @AKey.DecKeys[0]
  else
    AJob.Keys := @AKey.EncKeys[0];
  AJob.Input := AInput;
  AJob.Output := AOutput;
  AJob.IV := AIV;
  AJob.Blocks := ABlocks;
  AJob.Rounds := AKey.Rounds;
end;
{$IFEND}

{ ---------- key schedule ---------- }

function RALAESSubWord(AWord: Cardinal): Cardinal;
var
  vQ: TRALAESState;
begin
  vQ[0] := AWord;
  vQ[1] := AWord;
  vQ[2] := AWord;
  vQ[3] := AWord;
  vQ[4] := AWord;
  vQ[5] := AWord;
  vQ[6] := AWord;
  vQ[7] := AWord;
  Ortho(vQ);
  SBox(vQ);
  Ortho(vQ);
  Result := vQ[0];
end;

/// AValue times 2 in GF(2^8), with a mask instead of a branch.
function XTime(AValue: Cardinal): Cardinal; inline;
begin
  Result := ((AValue shl 1) xor ($1B and (0 - (AValue shr 7)))) and $FF;
end;

/// InvMixColumns of the 16 bytes at ABlock, in place, in constant time.
procedure InvMixBlock(ABlock: PByte);
var
  vCol: IntegerRAL;
  a0, a1, a2, a3: Cardinal;
  vP: PByte;

  function Mul9(AX: Cardinal): Cardinal;
  begin
    Result := XTime(XTime(XTime(AX))) xor AX;
  end;

  function Mul11(AX: Cardinal): Cardinal;
  begin
    Result := XTime(XTime(XTime(AX))) xor XTime(AX) xor AX;
  end;

  function Mul13(AX: Cardinal): Cardinal;
  begin
    Result := XTime(XTime(XTime(AX))) xor XTime(XTime(AX)) xor AX;
  end;

  function Mul14(AX: Cardinal): Cardinal;
  begin
    Result := XTime(XTime(XTime(AX))) xor XTime(XTime(AX)) xor XTime(AX);
  end;

begin
  for vCol := 0 to 3 do
  begin
    vP := ABlock + 4 * vCol;
    a0 := vP[0];
    a1 := vP[1];
    a2 := vP[2];
    a3 := vP[3];
    vP[0] := Byte(Mul14(a0) xor Mul11(a1) xor Mul13(a2) xor Mul9(a3));
    vP[1] := Byte(Mul9(a0) xor Mul14(a1) xor Mul11(a2) xor Mul13(a3));
    vP[2] := Byte(Mul13(a0) xor Mul9(a1) xor Mul14(a2) xor Mul11(a3));
    vP[3] := Byte(Mul11(a0) xor Mul13(a1) xor Mul9(a2) xor Mul14(a3));
  end;
end;

/// Fills every form of AExpanded from the ARounds + 1 round keys of AWords.
procedure FillFromWords(const AWords: array of Cardinal; ARounds: IntegerRAL;
  var AExpanded: TRALAESKey);
var
  vInt, vRound, vCol: IntegerRAL;
  vQ: TRALAESState;
begin
  AExpanded.Rounds := ARounds;
  for vInt := 0 to 4 * (ARounds + 1) - 1 do
    StoreLE(@AExpanded.EncKeys[4 * vInt], AWords[vInt]);

  { the equivalent inverse cipher of AES-NI: the round keys backwards, the
    inner ones through InvMixColumns }
  Move(AExpanded.EncKeys[16 * ARounds], AExpanded.DecKeys[0], 16);
  for vRound := 1 to ARounds - 1 do
  begin
    Move(AExpanded.EncKeys[16 * (ARounds - vRound)], AExpanded.DecKeys[16 * vRound], 16);
    InvMixBlock(@AExpanded.DecKeys[16 * vRound]);
  end;
  Move(AExpanded.EncKeys[0], AExpanded.DecKeys[16 * ARounds], 16);

  { the bitsliced form: each round key in both block slots }
  for vRound := 0 to ARounds do
  begin
    for vCol := 0 to 3 do
    begin
      vQ[2 * vCol] := AWords[4 * vRound + vCol];
      vQ[2 * vCol + 1] := AWords[4 * vRound + vCol];
    end;
    Ortho(vQ);
    Move(vQ[0], AExpanded.Sliced[8 * vRound], SizeOf(vQ));
  end;
  FillChar(vQ, SizeOf(vQ), 0);
end;

function RALAESExpandKey(AKey: PByte; AKeySize: IntegerRAL;
  out AExpanded: TRALAESKey): Boolean;
const
  cRcon: array[0..9] of Cardinal = ($01, $02, $04, $08, $10, $20, $40, $80, $1B, $36);
var
  vWords: array[0..59] of Cardinal;
  vNk, vRounds, vInt, vJ, vK: IntegerRAL;
  vTmp: Cardinal;
begin
  FillChar(AExpanded, SizeOf(AExpanded), 0);
  case AKeySize of
    16: vNk := 4;
    24: vNk := 6;
    32: vNk := 8;
  else
    Result := False;
    Exit;
  end;
  vRounds := vNk + 6;
  for vInt := 0 to vNk - 1 do
    vWords[vInt] := LoadLE(AKey + 4 * vInt);

  { FIPS-197 5.2 on little-endian words: RotWord is a rotation by 8 bits, the
    round constant goes into the low byte }
  vTmp := vWords[vNk - 1];
  vJ := 0;
  vK := 0;
  for vInt := vNk to 4 * (vRounds + 1) - 1 do
  begin
    if vJ = 0 then
      vTmp := RALAESSubWord((vTmp shr 8) or (vTmp shl 24)) xor cRcon[vK]
    else if (vNk > 6) and (vJ = 4) then
      vTmp := RALAESSubWord(vTmp);
    vTmp := vTmp xor vWords[vInt - vNk];
    vWords[vInt] := vTmp;
    Inc(vJ);
    if vJ = vNk then
    begin
      vJ := 0;
      Inc(vK);
    end;
  end;

  FillFromWords(vWords, vRounds, AExpanded);
  FillChar(vWords, SizeOf(vWords), 0);
  Result := True;
end;

procedure RALAESKeyFromRounds(ARoundKeys: PByte; ARounds: IntegerRAL;
  out AExpanded: TRALAESKey);
var
  vWords: array[0..59] of Cardinal;
  vInt: IntegerRAL;
begin
  FillChar(AExpanded, SizeOf(AExpanded), 0);
  if (ARounds <> 10) and (ARounds <> 12) and (ARounds <> 14) then
    Exit;
  for vInt := 0 to 4 * (ARounds + 1) - 1 do
    vWords[vInt] := LoadLE(ARoundKeys + 4 * vInt);
  FillFromWords(vWords, ARounds, AExpanded);
  FillChar(vWords, SizeOf(vWords), 0);
end;

procedure RALAESWipe(var AKey: TRALAESKey);
begin
  FillChar(AKey, SizeOf(AKey), 0);
end;

function RALAESHardware: Boolean;
begin
  Result := gHasAESNI and RALAESAllowHardware;
end;

{ ---------- the modes ---------- }

procedure RALAESEncryptECB(const AKey: TRALAESKey; AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
var
  vJob: TRALAESJob;
{$IFEND}
begin
  if ABlocks <= 0 then
    Exit;
  {$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
  if RALAESHardware then
  begin
    FillJob(vJob, AKey, False, nil, AInput, AOutput, ABlocks);
    NIEncryptECB(@vJob);
    Exit;
  end;
  {$IFEND}
  SlicedEncryptECB(AKey, AInput, AOutput, ABlocks);
end;

procedure RALAESDecryptECB(const AKey: TRALAESKey; AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
var
  vJob: TRALAESJob;
  vChain: array[0..15] of Byte;
{$IFEND}
begin
  if ABlocks <= 0 then
    Exit;
  {$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
  if RALAESHardware then
  begin
    { a block of CBC with a zero chain is a block of ECB }
    while ABlocks > 0 do
    begin
      FillChar(vChain, SizeOf(vChain), 0);
      FillJob(vJob, AKey, True, @vChain[0], AInput, AOutput, 1);
      NIDecryptCBC(@vJob);
      Inc(AInput, 16);
      Inc(AOutput, 16);
      Dec(ABlocks);
    end;
    Exit;
  end;
  {$IFEND}
  SlicedDecryptECB(AKey, AInput, AOutput, ABlocks);
end;

procedure RALAESEncryptCBC(const AKey: TRALAESKey; AIV, AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
var
  vJob: TRALAESJob;
{$IFEND}
begin
  if ABlocks <= 0 then
    Exit;
  {$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
  if RALAESHardware then
  begin
    FillJob(vJob, AKey, False, AIV, AInput, AOutput, ABlocks);
    NIEncryptCBC(@vJob);
    Exit;
  end;
  {$IFEND}
  SlicedEncryptCBC(AKey, AIV, AInput, AOutput, ABlocks);
end;

procedure RALAESDecryptCBC(const AKey: TRALAESKey; AIV, AInput, AOutput: PByte;
  ABlocks: IntegerRAL);
{$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
var
  vJob: TRALAESJob;
{$IFEND}
begin
  if ABlocks <= 0 then
    Exit;
  {$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
  if RALAESHardware then
  begin
    FillJob(vJob, AKey, True, AIV, AInput, AOutput, ABlocks);
    NIDecryptCBC(@vJob);
    Exit;
  end;
  {$IFEND}
  SlicedDecryptCBC(AKey, AIV, AInput, AOutput, ABlocks);
end;

procedure RALAESCTR32(const AKey: TRALAESKey; ACounter, AInput, AOutput: PByte;
  ALength: IntegerRAL);
const
  /// Key stream blocks made per pass.
  cChunk = 64;
var
  vStream: array[0..16 * cChunk - 1] of Byte;
  vBlocks, vInt, vBytes: IntegerRAL;
  vCount: Cardinal;
begin
  while ALength > 0 do
  begin
    vBlocks := (ALength + 15) div 16;
    if vBlocks > cChunk then
      vBlocks := cChunk;
    vCount := (Cardinal(ACounter[12]) shl 24) or (Cardinal(ACounter[13]) shl 16) or
      (Cardinal(ACounter[14]) shl 8) or Cardinal(ACounter[15]);
    for vInt := 0 to vBlocks - 1 do
    begin
      Move(ACounter^, vStream[16 * vInt], 12);
      vStream[16 * vInt + 12] := Byte(vCount shr 24);
      vStream[16 * vInt + 13] := Byte(vCount shr 16);
      vStream[16 * vInt + 14] := Byte(vCount shr 8);
      vStream[16 * vInt + 15] := Byte(vCount);
      vCount := vCount + 1;
    end;
    ACounter[12] := Byte(vCount shr 24);
    ACounter[13] := Byte(vCount shr 16);
    ACounter[14] := Byte(vCount shr 8);
    ACounter[15] := Byte(vCount);

    RALAESEncryptECB(AKey, @vStream[0], @vStream[0], vBlocks);
    vBytes := 16 * vBlocks;
    if vBytes > ALength then
      vBytes := ALength;
    XorBytes(AOutput, AInput, @vStream[0], vBytes);
    Inc(AInput, vBytes);
    Inc(AOutput, vBytes);
    Dec(ALength, vBytes);
  end;
  FillChar(vStream, SizeOf(vStream), 0);
end;

initialization
  {$IF DEFINED(RALAsmX86) OR DEFINED(RALAsmX64)}
  gHasAESNI := CPUHasAESNI;
  {$IFEND}

end.
