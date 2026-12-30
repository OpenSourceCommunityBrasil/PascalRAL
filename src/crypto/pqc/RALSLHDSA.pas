/// SLH-DSA (FIPS 205): the stateless hash-based digital signature algorithm, pure Pascal, no library.
unit RALSLHDSA;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALTools, RALSHA3, RALSHA2_32, RALSHA2_64, RALMLDSA;

type
  { The twelve parameter sets of FIPS 205: the hash family (SHA2 or SHAKE),
    the security category (128, 192, 256 bits) and "s" (small signature,
    slow) or "f" (fast, bigger signature). }
  TRALSLHDSAParam = (
    slhSHA2_128s, slhSHA2_128f, slhSHA2_192s, slhSHA2_192f, slhSHA2_256s, slhSHA2_256f,
    slhSHAKE_128s, slhSHAKE_128f, slhSHAKE_192s, slhSHAKE_192f, slhSHAKE_256s, slhSHAKE_256f);

/// Size in bytes of the public key (2 n).
function RALSLHDSAPublicKeySize(AParam: TRALSLHDSAParam): IntegerRAL;
/// Size in bytes of the private key (4 n).
function RALSLHDSAPrivateKeySize(AParam: TRALSLHDSAParam): IntegerRAL;
/// Size in bytes of a signature.
function RALSLHDSASignatureSize(AParam: TRALSLHDSAParam): IntegerRAL;

{ SLH-DSA.KeyGen_internal: the three seeds (n bytes each) in; the keys are
  PK.seed || PK.root and SK.seed || SK.prf || PK.seed || PK.root. }
procedure RALSLHDSAKeyGenInternal(AParam: TRALSLHDSAParam; const ASkSeed, ASkPrf,
  APkSeed: TBytes; out APublicKey, APrivateKey: TBytes);
/// SLH-DSA.KeyGen with random seeds; ASeed is SK.seed || SK.prf || PK.seed (3 n bytes).
procedure RALSLHDSAGenerateKeyPair(AParam: TRALSLHDSAParam; out APublicKey,
  APrivateKey, ASeed: TBytes);
{ SLH-DSA.Sign_internal over M' (the framed message). AOptRand is n bytes: the
  public seed (PK.seed) makes the signature deterministic; random bytes hedge it. }
function RALSLHDSASignInternal(AParam: TRALSLHDSAParam; const APrivateKey,
  AMPrime, AOptRand: TBytes): TBytes;
/// SLH-DSA.Verify_internal over M'.
function RALSLHDSAVerifyInternal(AParam: TRALSLHDSAParam; const APublicKey,
  AMPrime, ASignature: TBytes): boolean;
/// SLH-DSA.Sign (pure, with a context of up to 255 bytes); hedged unless ADeterministic.
function RALSLHDSASign(AParam: TRALSLHDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; ADeterministic: boolean = False): TBytes;
/// SLH-DSA.Verify (pure).
function RALSLHDSAVerify(AParam: TRALSLHDSAParam; const APublicKey, AMessage,
  AContext, ASignature: TBytes): boolean;
/// HashSLH-DSA.Sign (the pre-hash functions are those of HashML-DSA).
function RALSLHDSASignHash(AParam: TRALSLHDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; ADeterministic: boolean = False): TBytes;
/// HashSLH-DSA.Verify.
function RALSLHDSAVerifyHash(AParam: TRALSLHDSAParam; const APublicKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; const ASignature: TBytes): boolean;

implementation

type
  TAdrs = array[0..31] of Byte;

  TSP = record
    N, H, D, HP, A, K, M: IntegerRAL;
    Shake: boolean;
  end;

  TCtx = record
    P: TSP;
    PKSeed: TBytes;
    SKSeed: TBytes;
  end;

const
  WOTS_HASH = 0;
  WOTS_PK = 1;
  TREE = 2;
  FORS_TREE = 3;
  FORS_ROOTS = 4;
  WOTS_PRF = 5;
  FORS_PRF = 6;

function GetSP(AParam: TRALSLHDSAParam): TSP;
var
  vIdx: IntegerRAL;
begin
  vIdx := Ord(AParam) mod 6;
  Result.Shake := Ord(AParam) >= 6;
  case vIdx of
    0: begin Result.N := 16; Result.H := 63; Result.D := 7; Result.HP := 9; Result.A := 12; Result.K := 14; end;
    1: begin Result.N := 16; Result.H := 66; Result.D := 22; Result.HP := 3; Result.A := 6; Result.K := 33; end;
    2: begin Result.N := 24; Result.H := 63; Result.D := 7; Result.HP := 9; Result.A := 14; Result.K := 17; end;
    3: begin Result.N := 24; Result.H := 66; Result.D := 22; Result.HP := 3; Result.A := 8; Result.K := 33; end;
    4: begin Result.N := 32; Result.H := 64; Result.D := 8; Result.HP := 8; Result.A := 14; Result.K := 22; end;
  else
    begin Result.N := 32; Result.H := 68; Result.D := 17; Result.HP := 4; Result.A := 9; Result.K := 35; end;
  end;
  Result.M := (Result.K * Result.A + 7) div 8 + (Result.H - Result.H div Result.D + 7) div 8
    + (Result.H div Result.D + 7) div 8;
end;

function WLen(const P: TSP): IntegerRAL; inline;
begin
  Result := 2 * P.N + 3;
end;

function RALSLHDSAPublicKeySize(AParam: TRALSLHDSAParam): IntegerRAL;
begin
  Result := 2 * GetSP(AParam).N;
end;

function RALSLHDSAPrivateKeySize(AParam: TRALSLHDSAParam): IntegerRAL;
begin
  Result := 4 * GetSP(AParam).N;
end;

function RALSLHDSASignatureSize(AParam: TRALSLHDSAParam): IntegerRAL;
var
  P: TSP;
begin
  P := GetSP(AParam);
  Result := (1 + P.K * (1 + P.A) + P.H + P.D * WLen(P)) * P.N;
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

function Cat3(const A, B, C: TBytes): TBytes;
begin
  Result := Cat(Cat(A, B), C);
end;

procedure Wipe(var A: TBytes);
begin
  if Length(A) > 0 then
    FillChar(A[0], Length(A), 0);
end;

function AdrsBytes(const A: TAdrs): TBytes;
begin
  Result := nil;
  SetLength(Result, 32);
  Move(A[0], Result[0], 32);
end;

{ ---- ADRS ---- }

procedure SetU32(var A: TAdrs; AOff: IntegerRAL; AValue: Cardinal);
begin
  A[AOff] := Byte(AValue shr 24);
  A[AOff + 1] := Byte(AValue shr 16);
  A[AOff + 2] := Byte(AValue shr 8);
  A[AOff + 3] := Byte(AValue);
end;

function GetU32(const A: TAdrs; AOff: IntegerRAL): Cardinal;
begin
  Result := (Cardinal(A[AOff]) shl 24) or (Cardinal(A[AOff + 1]) shl 16)
    or (Cardinal(A[AOff + 2]) shl 8) or A[AOff + 3];
end;

procedure SetLayer(var A: TAdrs; AValue: Cardinal);
begin
  SetU32(A, 0, AValue);
end;

procedure SetTree(var A: TAdrs; AValue: UInt64RAL);
var
  I: IntegerRAL;
begin
  FillChar(A[4], 4, 0);
  for I := 0 to 7 do
    A[15 - I] := Byte(AValue shr (8 * I));
end;

procedure SetTypeClear(var A: TAdrs; AType: Cardinal);
begin
  SetU32(A, 16, AType);
  FillChar(A[20], 12, 0);
end;

procedure SetKeyPair(var A: TAdrs; AValue: Cardinal);
begin
  SetU32(A, 20, AValue);
end;

procedure SetChain(var A: TAdrs; AValue: Cardinal);
begin
  SetU32(A, 24, AValue);
end;

procedure SetTreeHeight(var A: TAdrs; AValue: Cardinal);
begin
  SetU32(A, 24, AValue);
end;

procedure SetHashAddr(var A: TAdrs; AValue: Cardinal);
begin
  SetU32(A, 28, AValue);
end;

procedure SetTreeIndex(var A: TAdrs; AValue: Cardinal);
begin
  SetU32(A, 28, AValue);
end;

{ ---- the hash functions of section 10 ---- }

function Trunc(const A: TBytes; N: IntegerRAL): TBytes;
begin
  Result := Copy(A, 0, N);
end;

function SHA256Of(const A: TBytes): TBytes;
var
  vH: TRALSHA2_32;
begin
  vH := TRALSHA2_32.Create;
  try
    vH.Version := rsv256;
    vH.HashBegin;
    if Length(A) > 0 then
      vH.HashUpdate(@A[0], Length(A));
    Result := vH.HashEnd;
  finally
    vH.Free;
  end;
end;

function SHA512Of(const A: TBytes): TBytes;
var
  vH: TRALSHA2_64;
begin
  vH := TRALSHA2_64.Create;
  try
    vH.Version := rsv512;
    vH.HashBegin;
    if Length(A) > 0 then
      vH.HashUpdate(@A[0], Length(A));
    Result := vH.HashEnd;
  finally
    vH.Free;
  end;
end;

function HMACOf(AUse512: boolean; const AKey, AData: TBytes): TBytes;
var
  vH32: TRALSHA2_32;
  vH64: TRALSHA2_64;
begin
  if AUse512 then
  begin
    vH64 := TRALSHA2_64.Create;
    try
      vH64.Version := rsv512;
      vH64.HMACBegin(AKey);
      if Length(AData) > 0 then
        vH64.HMACUpdate(@AData[0], Length(AData));
      Result := vH64.HMACEnd;
    finally
      vH64.Free;
    end;
  end
  else
  begin
    vH32 := TRALSHA2_32.Create;
    try
      vH32.Version := rsv256;
      vH32.HMACBegin(AKey);
      if Length(AData) > 0 then
        vH32.HMACUpdate(@AData[0], Length(AData));
      Result := vH32.HMACEnd;
    finally
      vH32.Free;
    end;
  end;
end;

{ MGF1 over SHA-256 or SHA-512 (RFC 8017) }
function MGF1(AUse512: boolean; const ASeed: TBytes; ALen: IntegerRAL): TBytes;
var
  vCnt: Cardinal;
  vBlock, vIn: TBytes;
  vPos: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, 0);
  vCnt := 0;
  SetLength(vIn, Length(ASeed) + 4);
  Move(ASeed[0], vIn[0], Length(ASeed));
  while Length(Result) < ALen do
  begin
    vIn[Length(ASeed)] := Byte(vCnt shr 24);
    vIn[Length(ASeed) + 1] := Byte(vCnt shr 16);
    vIn[Length(ASeed) + 2] := Byte(vCnt shr 8);
    vIn[Length(ASeed) + 3] := Byte(vCnt);
    if AUse512 then vBlock := SHA512Of(vIn) else vBlock := SHA256Of(vIn);
    vPos := Length(Result);
    SetLength(Result, vPos + Length(vBlock));
    Move(vBlock[0], Result[vPos], Length(vBlock));
    Inc(vCnt);
  end;
  SetLength(Result, ALen);
end;

function CompressAdrs(const A: TAdrs): TBytes;
begin
  Result := nil;
  SetLength(Result, 22);
  Result[0] := A[3];
  Move(A[8], Result[1], 8);
  Result[9] := A[19];
  Move(A[20], Result[10], 12);
end;

function Zeros(ACount: IntegerRAL): TBytes;
begin
  Result := nil;
  SetLength(Result, ACount);
  if ACount > 0 then
    FillChar(Result[0], ACount, 0);
end;

{ F, H and T_l all take the message already concatenated; ACat512 picks SHA-512
  for H and T_l in the categories 3 and 5 of the SHA2 family }
function HashFHT(const C: TCtx; const A: TAdrs; const AMsg: TBytes; AIsF: boolean): TBytes;
begin
  if C.P.Shake then
    Result := RALSHAKE256(Cat3(C.PKSeed, AdrsBytes(A), AMsg), C.P.N)
  else if AIsF or (C.P.N = 16) then
    Result := Trunc(SHA256Of(Cat3(Cat(C.PKSeed, Zeros(64 - C.P.N)), CompressAdrs(A), AMsg)), C.P.N)
  else
    Result := Trunc(SHA512Of(Cat3(Cat(C.PKSeed, Zeros(128 - C.P.N)), CompressAdrs(A), AMsg)), C.P.N);
end;

function FFunc(const C: TCtx; const A: TAdrs; const AMsg: TBytes): TBytes;
begin
  Result := HashFHT(C, A, AMsg, True);
end;

function HFunc(const C: TCtx; const A: TAdrs; const AL, AR: TBytes): TBytes;
begin
  Result := HashFHT(C, A, Cat(AL, AR), False);
end;

function TlFunc(const C: TCtx; const A: TAdrs; const AMsg: TBytes): TBytes;
begin
  Result := HashFHT(C, A, AMsg, False);
end;

function PRFFunc(const C: TCtx; const A: TAdrs): TBytes;
begin
  if C.P.Shake then
    Result := RALSHAKE256(Cat3(C.PKSeed, AdrsBytes(A), C.SKSeed), C.P.N)
  else
    Result := Trunc(SHA256Of(Cat3(Cat(C.PKSeed, Zeros(64 - C.P.N)), CompressAdrs(A), C.SKSeed)), C.P.N);
end;

function PRFMsg(const P: TSP; const ASkPrf, AOptRand, AMsg: TBytes): TBytes;
begin
  if P.Shake then
    Result := RALSHAKE256(Cat3(ASkPrf, AOptRand, AMsg), P.N)
  else
    Result := Trunc(HMACOf(P.N <> 16, ASkPrf, Cat(AOptRand, AMsg)), P.N);
end;

function HMsg(const P: TSP; const AR, APkSeed, APkRoot, AMsg: TBytes): TBytes;
var
  vInner: TBytes;
begin
  if P.Shake then
    Result := RALSHAKE256(Cat(Cat3(AR, APkSeed, APkRoot), AMsg), P.M)
  else
  begin
    vInner := Cat(Cat3(AR, APkSeed, APkRoot), AMsg);
    if P.N = 16 then
      Result := MGF1(False, Cat3(AR, APkSeed, SHA256Of(vInner)), P.M)
    else
      Result := MGF1(True, Cat3(AR, APkSeed, SHA512Of(vInner)), P.M);
  end;
end;

{ ---- WOTS+ (section 5) ---- }

function Chain(const C: TCtx; const AX: TBytes; AStart, ASteps: IntegerRAL; var A: TAdrs): TBytes;
var
  J: IntegerRAL;
begin
  Result := AX;
  for J := AStart to AStart + ASteps - 1 do
  begin
    SetHashAddr(A, J);
    Result := FFunc(C, A, Result);
  end;
end;

{ the message as 2n + 3 nibbles with the checksum (algorithms 7 and 8) }
procedure WotsDigits(const C: TCtx; const AMsg: TBytes; var ADigits: array of IntegerRAL);
var
  I, vCsum, vN2: IntegerRAL;
begin
  vN2 := 2 * C.P.N;
  vCsum := 0;
  for I := 0 to C.P.N - 1 do
  begin
    ADigits[2 * I] := AMsg[I] shr 4;
    ADigits[2 * I + 1] := AMsg[I] and 15;
  end;
  for I := 0 to vN2 - 1 do
    vCsum := vCsum + 15 - ADigits[I];
  vCsum := vCsum shl 4;
  ADigits[vN2] := (vCsum shr 12) and 15;
  ADigits[vN2 + 1] := (vCsum shr 8) and 15;
  ADigits[vN2 + 2] := (vCsum shr 4) and 15;
end;

function WotsPKGen(const C: TCtx; var A: TAdrs): TBytes;
var
  vSkAdrs, vPkAdrs: TAdrs;
  I, vLen: IntegerRAL;
  vSk, vTmp: TBytes;
begin
  vLen := WLen(C.P);
  vSkAdrs := A;
  SetTypeClear(vSkAdrs, WOTS_PRF);
  SetKeyPair(vSkAdrs, GetU32(A, 20));
  SetLength(vTmp, vLen * C.P.N);
  for I := 0 to vLen - 1 do
  begin
    SetChain(vSkAdrs, I);
    vSk := PRFFunc(C, vSkAdrs);
    SetChain(A, I);
    vSk := Chain(C, vSk, 0, 15, A);
    Move(vSk[0], vTmp[I * C.P.N], C.P.N);
  end;
  vPkAdrs := A;
  SetTypeClear(vPkAdrs, WOTS_PK);
  SetKeyPair(vPkAdrs, GetU32(A, 20));
  Result := TlFunc(C, vPkAdrs, vTmp);
end;

function WotsSign(const C: TCtx; const AMsg: TBytes; var A: TAdrs): TBytes;
var
  vSkAdrs: TAdrs;
  vDig: array of IntegerRAL;
  I, vLen: IntegerRAL;
  vSk: TBytes;
begin
  Result := nil;
  vLen := WLen(C.P);
  SetLength(vDig, vLen);
  WotsDigits(C, AMsg, vDig);
  vSkAdrs := A;
  SetTypeClear(vSkAdrs, WOTS_PRF);
  SetKeyPair(vSkAdrs, GetU32(A, 20));
  SetLength(Result, vLen * C.P.N);
  for I := 0 to vLen - 1 do
  begin
    SetChain(vSkAdrs, I);
    vSk := PRFFunc(C, vSkAdrs);
    SetChain(A, I);
    vSk := Chain(C, vSk, 0, vDig[I], A);
    Move(vSk[0], Result[I * C.P.N], C.P.N);
  end;
end;

function WotsPKFromSig(const C: TCtx; const ASig: TBytes; ASigOff: IntegerRAL;
  const AMsg: TBytes; var A: TAdrs): TBytes;
var
  vPkAdrs: TAdrs;
  vDig: array of IntegerRAL;
  I, vLen: IntegerRAL;
  vX, vTmp: TBytes;
begin
  vLen := WLen(C.P);
  SetLength(vDig, vLen);
  WotsDigits(C, AMsg, vDig);
  SetLength(vTmp, vLen * C.P.N);
  for I := 0 to vLen - 1 do
  begin
    SetChain(A, I);
    vX := Copy(ASig, ASigOff + I * C.P.N, C.P.N);
    vX := Chain(C, vX, vDig[I], 15 - vDig[I], A);
    Move(vX[0], vTmp[I * C.P.N], C.P.N);
  end;
  vPkAdrs := A;
  SetTypeClear(vPkAdrs, WOTS_PK);
  SetKeyPair(vPkAdrs, GetU32(A, 20));
  Result := TlFunc(C, vPkAdrs, vTmp);
end;

{ ---- XMSS (section 6) ---- }

{ xmss_node: the node I at height Z of the tree ADRS names }
function XmssNode(const C: TCtx; AI, AZ: IntegerRAL; var A: TAdrs): TBytes;
var
  vL, vR: TBytes;
begin
  if AZ = 0 then
  begin
    SetTypeClear(A, WOTS_HASH);
    SetKeyPair(A, AI);
    Result := WotsPKGen(C, A);
    Exit;
  end;
  vL := XmssNode(C, 2 * AI, AZ - 1, A);
  vR := XmssNode(C, 2 * AI + 1, AZ - 1, A);
  SetTypeClear(A, TREE);
  SetTreeHeight(A, AZ);
  SetTreeIndex(A, AI);
  Result := HFunc(C, A, vL, vR);
end;

function XmssSign(const C: TCtx; const AMsg: TBytes; AIdx: IntegerRAL; var A: TAdrs): TBytes;
var
  J, K: IntegerRAL;
  vAuth, vSig, vNode: TBytes;
begin
  SetLength(vAuth, C.P.HP * C.P.N);
  for J := 0 to C.P.HP - 1 do
  begin
    K := (AIdx shr J) xor 1;
    vNode := XmssNode(C, K, J, A);
    Move(vNode[0], vAuth[J * C.P.N], C.P.N);
  end;
  SetTypeClear(A, WOTS_HASH);
  SetKeyPair(A, AIdx);
  vSig := WotsSign(C, AMsg, A);
  Result := Cat(vSig, vAuth);
end;

function XmssPKFromSig(const C: TCtx; AIdx: IntegerRAL; const ASig: TBytes;
  ASigOff: IntegerRAL; const AMsg: TBytes; var A: TAdrs): TBytes;
var
  K, vLen: IntegerRAL;
  vNode, vAuth: TBytes;
begin
  vLen := WLen(C.P) * C.P.N;
  SetTypeClear(A, WOTS_HASH);
  SetKeyPair(A, AIdx);
  vNode := WotsPKFromSig(C, ASig, ASigOff, AMsg, A);
  SetTypeClear(A, TREE);
  SetTreeIndex(A, AIdx);
  for K := 0 to C.P.HP - 1 do
  begin
    vAuth := Copy(ASig, ASigOff + vLen + K * C.P.N, C.P.N);
    SetTreeHeight(A, K + 1);
    if (AIdx shr K) and 1 = 0 then
    begin
      SetTreeIndex(A, GetU32(A, 28) div 2);
      vNode := HFunc(C, A, vNode, vAuth);
    end
    else
    begin
      SetTreeIndex(A, (GetU32(A, 28) - 1) div 2);
      vNode := HFunc(C, A, vAuth, vNode);
    end;
  end;
  Result := vNode;
end;

{ ---- hypertree (section 7) ---- }

function HtPKGen(const C: TCtx): TBytes;
var
  A: TAdrs;
begin
  FillChar(A, SizeOf(A), 0);
  SetLayer(A, C.P.D - 1);
  SetTree(A, 0);
  Result := XmssNode(C, 0, C.P.HP, A);
end;

function HtSign(const C: TCtx; const AMsg: TBytes; AIdxTree: UInt64RAL; AIdxLeaf: IntegerRAL): TBytes;
var
  A: TAdrs;
  J: IntegerRAL;
  vTmp, vRoot: TBytes;
begin
  FillChar(A, SizeOf(A), 0);
  SetTree(A, AIdxTree);
  vTmp := XmssSign(C, AMsg, AIdxLeaf, A);
  Result := vTmp;
  vRoot := XmssPKFromSig(C, AIdxLeaf, vTmp, 0, AMsg, A);
  for J := 1 to C.P.D - 1 do
  begin
    AIdxLeaf := Integer(AIdxTree and ((UInt64RAL(1) shl C.P.HP) - 1));
    AIdxTree := AIdxTree shr C.P.HP;
    SetLayer(A, J);
    SetTree(A, AIdxTree);
    vTmp := XmssSign(C, vRoot, AIdxLeaf, A);
    Result := Cat(Result, vTmp);
    if J < C.P.D - 1 then
      vRoot := XmssPKFromSig(C, AIdxLeaf, vTmp, 0, vRoot, A);
  end;
end;

function HtVerify(const C: TCtx; const AMsg, ASig: TBytes; AIdxTree: UInt64RAL;
  AIdxLeaf: IntegerRAL; const ARoot: TBytes): boolean;
var
  A: TAdrs;
  J, vXLen, vDiff: IntegerRAL;
  vNode: TBytes;
begin
  vXLen := (WLen(C.P) + C.P.HP) * C.P.N;
  FillChar(A, SizeOf(A), 0);
  SetTree(A, AIdxTree);
  vNode := XmssPKFromSig(C, AIdxLeaf, ASig, 0, AMsg, A);
  for J := 1 to C.P.D - 1 do
  begin
    AIdxLeaf := Integer(AIdxTree and ((UInt64RAL(1) shl C.P.HP) - 1));
    AIdxTree := AIdxTree shr C.P.HP;
    SetLayer(A, J);
    SetTree(A, AIdxTree);
    vNode := XmssPKFromSig(C, AIdxLeaf, ASig, J * vXLen, vNode, A);
  end;
  vDiff := 0;
  for J := 0 to C.P.N - 1 do
    vDiff := vDiff or (vNode[J] xor ARoot[J]);
  Result := vDiff = 0;
end;

{ ---- FORS (section 8) ---- }

function ForsSKGen(const C: TCtx; var A: TAdrs; AIdx: IntegerRAL): TBytes;
var
  vSkAdrs: TAdrs;
begin
  vSkAdrs := A;
  SetTypeClear(vSkAdrs, FORS_PRF);
  SetKeyPair(vSkAdrs, GetU32(A, 20));
  SetTreeHeight(vSkAdrs, 0);
  SetTreeIndex(vSkAdrs, AIdx);
  Result := PRFFunc(C, vSkAdrs);
end;

function ForsNode(const C: TCtx; AI, AZ: IntegerRAL; var A: TAdrs): TBytes;
var
  vSk, vL, vR: TBytes;
begin
  if AZ = 0 then
  begin
    vSk := ForsSKGen(C, A, AI);
    SetTreeHeight(A, 0);
    SetTreeIndex(A, AI);
    Result := FFunc(C, A, vSk);
    Exit;
  end;
  vL := ForsNode(C, 2 * AI, AZ - 1, A);
  vR := ForsNode(C, 2 * AI + 1, AZ - 1, A);
  SetTreeHeight(A, AZ);
  SetTreeIndex(A, AI);
  Result := HFunc(C, A, vL, vR);
end;

{ base_2^b of the first bytes of AMd, most significant bit first (algorithm 4) }
procedure Base2b(const AMd: TBytes; ABits, ACount: IntegerRAL; var AOut: array of IntegerRAL);
var
  vIn, vBits, I: IntegerRAL;
  vTotal: UInt64RAL;
begin
  vIn := 0;
  vBits := 0;
  vTotal := 0;
  for I := 0 to ACount - 1 do
  begin
    while vBits < ABits do
    begin
      vTotal := (vTotal shl 8) + AMd[vIn];
      Inc(vIn);
      Inc(vBits, 8);
    end;
    Dec(vBits, ABits);
    AOut[I] := Integer((vTotal shr vBits) and ((UInt64RAL(1) shl ABits) - 1));
    vTotal := vTotal and ((UInt64RAL(1) shl vBits) - 1);
  end;
end;

function ForsSign(const C: TCtx; const AMd: TBytes; var A: TAdrs): TBytes;
var
  vIdx: array of IntegerRAL;
  I, J, S, vPos: IntegerRAL;
  vSk, vNode: TBytes;
begin
  Result := nil;
  SetLength(vIdx, C.P.K);
  Base2b(AMd, C.P.A, C.P.K, vIdx);
  SetLength(Result, C.P.K * (1 + C.P.A) * C.P.N);
  vPos := 0;
  for I := 0 to C.P.K - 1 do
  begin
    vSk := ForsSKGen(C, A, I * (1 shl C.P.A) + vIdx[I]);
    Move(vSk[0], Result[vPos], C.P.N);
    Inc(vPos, C.P.N);
    for J := 0 to C.P.A - 1 do
    begin
      S := (vIdx[I] shr J) xor 1;
      vNode := ForsNode(C, I * (1 shl (C.P.A - J)) + S, J, A);
      Move(vNode[0], Result[vPos], C.P.N);
      Inc(vPos, C.P.N);
    end;
  end;
end;

function ForsPKFromSig(const C: TCtx; const ASig: TBytes; ASigOff: IntegerRAL;
  const AMd: TBytes; var A: TAdrs): TBytes;
var
  vIdx: array of IntegerRAL;
  I, J, vPos: IntegerRAL;
  vNode, vAuth, vRoots: TBytes;
  vPkAdrs: TAdrs;
begin
  SetLength(vIdx, C.P.K);
  Base2b(AMd, C.P.A, C.P.K, vIdx);
  SetLength(vRoots, C.P.K * C.P.N);
  vPos := ASigOff;
  for I := 0 to C.P.K - 1 do
  begin
    vNode := Copy(ASig, vPos, C.P.N);
    Inc(vPos, C.P.N);
    SetTreeHeight(A, 0);
    SetTreeIndex(A, I * (1 shl C.P.A) + vIdx[I]);
    vNode := FFunc(C, A, vNode);
    for J := 0 to C.P.A - 1 do
    begin
      vAuth := Copy(ASig, vPos, C.P.N);
      Inc(vPos, C.P.N);
      SetTreeHeight(A, J + 1);
      if (vIdx[I] shr J) and 1 = 0 then
      begin
        SetTreeIndex(A, GetU32(A, 28) div 2);
        vNode := HFunc(C, A, vNode, vAuth);
      end
      else
      begin
        SetTreeIndex(A, (GetU32(A, 28) - 1) div 2);
        vNode := HFunc(C, A, vAuth, vNode);
      end;
    end;
    Move(vNode[0], vRoots[I * C.P.N], C.P.N);
  end;
  vPkAdrs := A;
  SetTypeClear(vPkAdrs, FORS_ROOTS);
  SetKeyPair(vPkAdrs, GetU32(A, 20));
  Result := TlFunc(C, vPkAdrs, vRoots);
end;

{ ---- the signature (section 9) ---- }

procedure MakeCtx(AParam: TRALSLHDSAParam; const ASkSeed, APkSeed: TBytes; out C: TCtx);
begin
  C.P := GetSP(AParam);
  C.PKSeed := APkSeed;
  C.SKSeed := ASkSeed;
end;

procedure RALSLHDSAKeyGenInternal(AParam: TRALSLHDSAParam; const ASkSeed, ASkPrf,
  APkSeed: TBytes; out APublicKey, APrivateKey: TBytes);
var
  C: TCtx;
  vRoot: TBytes;
begin
  C.P := GetSP(AParam);
  if (Length(ASkSeed) <> C.P.N) or (Length(ASkPrf) <> C.P.N) or (Length(APkSeed) <> C.P.N) then
    raise ERALException.Create('SLH-DSA: the seeds must have n bytes each');
  MakeCtx(AParam, ASkSeed, APkSeed, C);
  vRoot := HtPKGen(C);
  APublicKey := Cat(APkSeed, vRoot);
  APrivateKey := Cat(Cat(ASkSeed, ASkPrf), APublicKey);
end;

procedure RALSLHDSAGenerateKeyPair(AParam: TRALSLHDSAParam; out APublicKey,
  APrivateKey, ASeed: TBytes);
var
  vN: IntegerRAL;
begin
  vN := GetSP(AParam).N;
  ASeed := RandomBytes(3 * vN);
  RALSLHDSAKeyGenInternal(AParam, Copy(ASeed, 0, vN), Copy(ASeed, vN, vN),
    Copy(ASeed, 2 * vN, vN), APublicKey, APrivateKey);
end;

{ splits the H_msg digest into md, idx_tree and idx_leaf }
procedure SplitDigest(const P: TSP; const ADigest: TBytes; out AMd: TBytes;
  out AIdxTree: UInt64RAL; out AIdxLeaf: IntegerRAL);
var
  vMdLen, vTreeLen, vLeafLen, I: IntegerRAL;
  vT: UInt64RAL;
begin
  vMdLen := (P.K * P.A + 7) div 8;
  vTreeLen := (P.H - P.H div P.D + 7) div 8;
  vLeafLen := (P.H div P.D + 7) div 8;
  AMd := Copy(ADigest, 0, vMdLen);
  vT := 0;
  for I := 0 to vTreeLen - 1 do
    vT := (vT shl 8) or ADigest[vMdLen + I];
  if P.H - P.H div P.D < 64 then
    vT := vT and ((UInt64RAL(1) shl (P.H - P.H div P.D)) - 1);
  AIdxTree := vT;
  vT := 0;
  for I := 0 to vLeafLen - 1 do
    vT := (vT shl 8) or ADigest[vMdLen + vTreeLen + I];
  AIdxLeaf := Integer(vT and ((UInt64RAL(1) shl (P.H div P.D)) - 1));
end;

function RALSLHDSASignInternal(AParam: TRALSLHDSAParam; const APrivateKey,
  AMPrime, AOptRand: TBytes): TBytes;
var
  C: TCtx;
  vN: IntegerRAL;
  vR, vDigest, vMd, vFors, vPkFors, vHt, vSkPrf, vPkRoot: TBytes;
  vIdxTree: UInt64RAL;
  vIdxLeaf: IntegerRAL;
  A: TAdrs;
begin
  C.P := GetSP(AParam);
  vN := C.P.N;
  if (Length(APrivateKey) <> 4 * vN) or (Length(AOptRand) <> vN) then
    raise ERALException.Create('SLH-DSA: wrong size of the private key or of the randomness');
  MakeCtx(AParam, Copy(APrivateKey, 0, vN), Copy(APrivateKey, 2 * vN, vN), C);
  vSkPrf := Copy(APrivateKey, vN, vN);
  vPkRoot := Copy(APrivateKey, 3 * vN, vN);
  vR := PRFMsg(C.P, vSkPrf, AOptRand, AMPrime);
  vDigest := HMsg(C.P, vR, C.PKSeed, vPkRoot, AMPrime);
  SplitDigest(C.P, vDigest, vMd, vIdxTree, vIdxLeaf);
  FillChar(A, SizeOf(A), 0);
  SetTree(A, vIdxTree);
  SetTypeClear(A, FORS_TREE);
  SetKeyPair(A, vIdxLeaf);
  vFors := ForsSign(C, vMd, A);
  vPkFors := ForsPKFromSig(C, vFors, 0, vMd, A);
  vHt := HtSign(C, vPkFors, vIdxTree, vIdxLeaf);
  Result := Cat3(vR, vFors, vHt);
  Wipe(C.SKSeed);
  Wipe(vSkPrf);
end;

function RALSLHDSAVerifyInternal(AParam: TRALSLHDSAParam; const APublicKey,
  AMPrime, ASignature: TBytes): boolean;
var
  C: TCtx;
  vN, vForsLen: IntegerRAL;
  vR, vDigest, vMd, vPkFors, vHt, vPkRoot: TBytes;
  vIdxTree: UInt64RAL;
  vIdxLeaf: IntegerRAL;
  A: TAdrs;
begin
  C.P := GetSP(AParam);
  vN := C.P.N;
  Result := (Length(APublicKey) = 2 * vN) and (Length(ASignature) = RALSLHDSASignatureSize(AParam));
  if not Result then
    Exit;
  MakeCtx(AParam, nil, Copy(APublicKey, 0, vN), C);
  vPkRoot := Copy(APublicKey, vN, vN);
  vR := Copy(ASignature, 0, vN);
  vForsLen := C.P.K * (1 + C.P.A) * vN;
  vHt := Copy(ASignature, vN + vForsLen, Length(ASignature) - vN - vForsLen);
  vDigest := HMsg(C.P, vR, C.PKSeed, vPkRoot, AMPrime);
  SplitDigest(C.P, vDigest, vMd, vIdxTree, vIdxLeaf);
  FillChar(A, SizeOf(A), 0);
  SetTree(A, vIdxTree);
  SetTypeClear(A, FORS_TREE);
  SetKeyPair(A, vIdxLeaf);
  vPkFors := ForsPKFromSig(C, ASignature, vN, vMd, A);
  Result := HtVerify(C, vPkFors, vHt, vIdxTree, vIdxLeaf, vPkRoot);
end;

function RndFor(AParam: TRALSLHDSAParam; const APrivateKey: TBytes; ADeterministic: boolean): TBytes;
var
  vN: IntegerRAL;
begin
  vN := GetSP(AParam).N;
  if ADeterministic then
    Result := Copy(APrivateKey, 2 * vN, vN)
  else
    Result := RandomBytes(vN);
end;

function RALSLHDSASign(AParam: TRALSLHDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; ADeterministic: boolean): TBytes;
begin
  if Length(APrivateKey) <> 4 * GetSP(AParam).N then
    raise ERALException.Create('SLH-DSA: wrong size of the private key');
  Result := RALSLHDSASignInternal(AParam, APrivateKey,
    RALMLDSAFrameMessage(AMessage, AContext), RndFor(AParam, APrivateKey, ADeterministic));
end;

function RALSLHDSAVerify(AParam: TRALSLHDSAParam; const APublicKey, AMessage,
  AContext, ASignature: TBytes): boolean;
begin
  Result := (Length(AContext) <= 255) and RALSLHDSAVerifyInternal(AParam, APublicKey,
    RALMLDSAFrameMessage(AMessage, AContext), ASignature);
end;

function RALSLHDSASignHash(AParam: TRALSLHDSAParam; const APrivateKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; ADeterministic: boolean): TBytes;
begin
  if Length(APrivateKey) <> 4 * GetSP(AParam).N then
    raise ERALException.Create('SLH-DSA: wrong size of the private key');
  Result := RALSLHDSASignInternal(AParam, APrivateKey,
    RALMLDSAFrameHashed(AMessage, AContext, AHash), RndFor(AParam, APrivateKey, ADeterministic));
end;

function RALSLHDSAVerifyHash(AParam: TRALSLHDSAParam; const APublicKey, AMessage,
  AContext: TBytes; AHash: TRALMLDSAPreHash; const ASignature: TBytes): boolean;
begin
  Result := (Length(AContext) <= 255) and RALSLHDSAVerifyInternal(AParam, APublicKey,
    RALMLDSAFrameHashed(AMessage, AContext, AHash), ASignature);
end;

end.
