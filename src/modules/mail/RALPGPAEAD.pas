{ The AEAD side of OpenPGP (RFC 9580): the version 2 Symmetrically Encrypted and
  Integrity Protected Data packet (chunks of EAX, OCB or GCM, a final tag over the
  total length), the key encryption key HKDF of the AEAD-protected secret keys and
  of the version 6 SKESK, and the S2K Argon2 derivation. Nothing here knows keys
  or packets of the rest of OpenPGP: it takes and gives bytes. }
unit RALPGPAEAD;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils,
  RALTypes, RALExceptions, RALTools, RALHKDF, RALAESGCM, RALAESOCB, RALAESEAX,
  RALArgon2;

const
  /// AEAD algorithm id: EAX.
  PGP_AEAD_EAX = 1;
  /// AEAD algorithm id: OCB.
  PGP_AEAD_OCB = 2;
  /// AEAD algorithm id: GCM.
  PGP_AEAD_GCM = 3;
  /// The chunk size octet the writer uses: 2^(c + 6) octets, 64 KiB here.
  PGP_CHUNK_DEFAULT = 10;
  /// The largest Argon2 memory exponent a message or key may ask for: 2^21 KiB, 2 GiB (the first
  /// recommendation of RFC 9106); a key or message can carry any cost, so it is bounded.
  PGP_ARGON2_MAX_MEMORY_EXP = 21;
  /// The most Argon2 passes a message or key may ask for.
  PGP_ARGON2_MAX_PASSES = 16;
  /// The largest chunk size octet a writer may use (4 MiB chunks).
  PGP_CHUNK_MAX = 16;

type
  /// The parameters of the S2K Argon2 specifier (RFC 9580 3.7.1.4).
  TRALPGPArgon2 = record
    /// The 16-octet salt.
    Salt: TBytes;
    /// The number of passes (t).
    Passes: Byte;
    /// The degree of parallelism (p).
    Parallelism: Byte;
    /// The memory exponent: 2^M KiB.
    MemoryExp: Byte;
  end;

/// The nonce size of an AEAD algorithm (EAX 16, OCB 15, GCM 12), 0 when unknown.
function RALPGPAEADNonceSize(AAEAD: Byte): IntegerRAL;
/// The key size of AES algorithm id 7, 8 or 9 (16, 24, 32); 0 for another.
function RALPGPAESKeySize(ASym: Byte): IntegerRAL;
/// Encrypts AData: the ciphertext followed by the 16-octet tag.
function RALPGPAEADSeal(AAEAD: Byte; const AKey, ANonce, AAD, AData: TBytes): TBytes;
{ Decrypts ACipherTag (ciphertext and tag); False when the tag is wrong or the
  algorithm is unknown. }
function RALPGPAEADOpen(AAEAD: Byte; const AKey, ANonce, AAD, ACipherTag: TBytes;
  out APlain: TBytes): Boolean;

{ The body of a version 2 SEIPD packet holding APlain under ASessionKey (whose
  length decides AES-128, -192 or -256 together with ASym). AChunk is the chunk size
  octet. }
function RALPGPSEIPD2Build(const APlain, ASessionKey: TBytes; ASym, AAEAD, AChunk: Byte): TBytes;
{ Decrypts the body of a version 2 SEIPD packet; False when anything does not
  authenticate (a chunk, the final tag, a cut message) or the header is out of range. }
function RALPGPSEIPD2Open(const ABody, ASessionKey: TBytes; out APlain: TBytes;
  out ASym: Byte): Boolean;

{ The key encryption key of a v6 SKESK or of an AEAD-protected secret key:
  HKDF-SHA256 of the S2K key with the info (tag byte, version, cipher, AEAD). }
function RALPGPKeyKEK(const AS2KKey: TBytes; APacketTag, AVersion, ASym, AAEAD: Byte): TBytes;
/// The key an S2K Argon2 specifier derives from a passphrase, ALength octets.
function RALPGPS2KArgon2(const AParams: TRALPGPArgon2; const APassphrase: TBytes;
  ALength: IntegerRAL): TBytes;

implementation

function RALPGPAEADNonceSize(AAEAD: Byte): IntegerRAL;
begin
  case AAEAD of
    PGP_AEAD_EAX: Result := 16;
    PGP_AEAD_OCB: Result := 15;
    PGP_AEAD_GCM: Result := 12;
  else
    Result := 0;
  end;
end;

function RALPGPAESKeySize(ASym: Byte): IntegerRAL;
begin
  case ASym of
    7: Result := 16;
    8: Result := 24;
    9: Result := 32;
  else
    Result := 0;
  end;
end;

function RALPGPAEADSeal(AAEAD: Byte; const AKey, ANonce, AAD, AData: TBytes): TBytes;
begin
  case AAEAD of
    PGP_AEAD_EAX: Result := RALAESEAXEncrypt(AKey, ANonce, AAD, AData);
    PGP_AEAD_OCB: Result := RALAESOCBEncrypt(AKey, ANonce, AAD, AData);
    PGP_AEAD_GCM: Result := RALAESGCMEncrypt(AKey, ANonce, AAD, AData);
  else
    raise ERALException.Create('unknown AEAD algorithm');
  end;
end;

function RALPGPAEADOpen(AAEAD: Byte; const AKey, ANonce, AAD, ACipherTag: TBytes;
  out APlain: TBytes): Boolean;
begin
  SetLength(APlain, 0);
  case AAEAD of
    PGP_AEAD_EAX: Result := RALAESEAXDecrypt(AKey, ANonce, AAD, ACipherTag, APlain);
    PGP_AEAD_OCB: Result := RALAESOCBDecrypt(AKey, ANonce, AAD, ACipherTag, APlain);
    PGP_AEAD_GCM: Result := RALAESGCMDecrypt(AKey, ANonce, AAD, ACipherTag, APlain);
  else
    Result := False;
  end;
end;

function Cat2(const A, B: TBytes): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(A) + Length(B));
  if Length(A) > 0 then
    Move(A[0], Result[0], Length(A));
  if Length(B) > 0 then
    Move(B[0], Result[Length(A)], Length(B));
end;

function ChunkNonce(const AIV: TBytes; AIndex: Int64RAL): TBytes;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, Length(AIV) + 8);
  if Length(AIV) > 0 then
    Move(AIV[0], Result[0], Length(AIV));
  for vInt := 0 to 7 do
    Result[Length(AIV) + vInt] := Byte((AIndex shr (8 * (7 - vInt))) and $FF);
end;

{ The HKDF output of a SEIPD2: the message key and the IV. }
procedure SEIPD2Keys(const ASessionKey, ASalt, AInfo: TBytes; AKeySize, ANonceSize: IntegerRAL;
  out AKey, AIV: TBytes);
var
  vOKM: TBytes;
begin
  vOKM := RALHKDFDerive(rhkSHA256, ASessionKey, ASalt, AInfo, AKeySize + ANonceSize - 8);
  SetLength(AKey, AKeySize);
  Move(vOKM[0], AKey[0], AKeySize);
  SetLength(AIV, ANonceSize - 8);
  Move(vOKM[AKeySize], AIV[0], ANonceSize - 8);
  FillChar(vOKM[0], Length(vOKM), 0);
end;

function RALPGPSEIPD2Build(const APlain, ASessionKey: TBytes; ASym, AAEAD, AChunk: Byte): TBytes;
var
  vSalt, vKey, vIV, vInfo, vChunk, vSealed, vAD, vTail: TBytes;
  vSize, vPos, vTake: Int64RAL;
  vIndex: Int64RAL;
  vInt: IntegerRAL;
  vOut: TBytes;
begin
  if (RALPGPAESKeySize(ASym) <> Length(ASessionKey)) or (RALPGPAEADNonceSize(AAEAD) = 0) or
    (AChunk > PGP_CHUNK_MAX) then
    raise ERALException.Create('invalid SEIPD v2 parameters');
  vSalt := RandomBytes(32);
  SetLength(vInfo, 5);
  vInfo[0] := $D2;
  vInfo[1] := 2;
  vInfo[2] := ASym;
  vInfo[3] := AAEAD;
  vInfo[4] := AChunk;
  SEIPD2Keys(ASessionKey, vSalt, vInfo, Length(ASessionKey), RALPGPAEADNonceSize(AAEAD), vKey, vIV);
  vSize := Int64RAL(1) shl (AChunk + 6);
  SetLength(vOut, 4 + 32);
  vOut[0] := 2;
  vOut[1] := ASym;
  vOut[2] := AAEAD;
  vOut[3] := AChunk;
  Move(vSalt[0], vOut[4], 32);
  vPos := 0;
  vIndex := 0;
  while vPos < Length(APlain) do
  begin
    vTake := Length(APlain) - vPos;
    if vTake > vSize then
      vTake := vSize;
    SetLength(vChunk, vTake);
    Move(APlain[vPos], vChunk[0], vTake);
    vSealed := RALPGPAEADSeal(AAEAD, vKey, ChunkNonce(vIV, vIndex), vInfo, vChunk);
    vOut := Cat2(vOut, vSealed);
    Inc(vPos, vTake);
    Inc(vIndex);
  end;
  SetLength(vTail, 8);
  for vInt := 0 to 7 do
    vTail[vInt] := Byte((Int64RAL(Length(APlain)) shr (8 * (7 - vInt))) and $FF);
  vAD := Cat2(vInfo, vTail);
  vSealed := RALPGPAEADSeal(AAEAD, vKey, ChunkNonce(vIV, vIndex), vAD, nil);
  Result := Cat2(vOut, vSealed);
  FillChar(vKey[0], Length(vKey), 0);
end;

function RALPGPSEIPD2Open(const ABody, ASessionKey: TBytes; out APlain: TBytes;
  out ASym: Byte): Boolean;
var
  vSalt, vKey, vIV, vInfo, vChunk, vOpen, vAD, vTail, vFinal: TBytes;
  vAEAD, vChunkByte: Byte;
  vNonce, vSize, vPos, vEnd, vTake, vTotal, vIndex: Int64RAL;
  vInt: IntegerRAL;
begin
  Result := False;
  SetLength(APlain, 0);
  ASym := 0;
  if (Length(ABody) < 4 + 32 + 16) or (ABody[0] <> 2) then
    Exit;
  ASym := ABody[1];
  vAEAD := ABody[2];
  vChunkByte := ABody[3];
  if (RALPGPAESKeySize(ASym) <> Length(ASessionKey)) or (RALPGPAEADNonceSize(vAEAD) = 0) or
    (vChunkByte > PGP_CHUNK_MAX) then
    Exit;
  vNonce := RALPGPAEADNonceSize(vAEAD);
  SetLength(vSalt, 32);
  Move(ABody[4], vSalt[0], 32);
  SetLength(vInfo, 5);
  vInfo[0] := $D2;
  vInfo[1] := 2;
  vInfo[2] := ASym;
  vInfo[3] := vAEAD;
  vInfo[4] := vChunkByte;
  SEIPD2Keys(ASessionKey, vSalt, vInfo, Length(ASessionKey), vNonce, vKey, vIV);
  vSize := Int64RAL(1) shl (vChunkByte + 6);
  { the last 16 octets are the final tag; the rest are chunks of vSize + 16 octets }
  vEnd := Length(ABody) - 16;
  vPos := 36;
  vTotal := 0;
  vIndex := 0;
  while vPos < vEnd do
  begin
    vTake := vEnd - vPos;
    if vTake > vSize + 16 then
      vTake := vSize + 16;
    if vTake <= 16 then
      Exit;
    SetLength(vChunk, vTake);
    Move(ABody[vPos], vChunk[0], vTake);
    if not RALPGPAEADOpen(vAEAD, vKey, ChunkNonce(vIV, vIndex), vInfo, vChunk, vOpen) then
    begin
      SetLength(APlain, 0);
      Exit;
    end;
    APlain := Cat2(APlain, vOpen);
    Inc(vPos, vTake);
    Inc(vTotal, Length(vOpen));
    Inc(vIndex);
  end;
  SetLength(vTail, 8);
  for vInt := 0 to 7 do
    vTail[vInt] := Byte((vTotal shr (8 * (7 - vInt))) and $FF);
  vAD := Cat2(vInfo, vTail);
  SetLength(vFinal, 16);
  Move(ABody[vPos], vFinal[0], 16);
  if not RALPGPAEADOpen(vAEAD, vKey, ChunkNonce(vIV, vIndex), vAD, vFinal, vOpen) then
  begin
    SetLength(APlain, 0);
    Exit;
  end;
  FillChar(vKey[0], Length(vKey), 0);
  Result := True;
end;

function RALPGPKeyKEK(const AS2KKey: TBytes; APacketTag, AVersion, ASym, AAEAD: Byte): TBytes;
var
  vInfo: TBytes;
begin
  SetLength(vInfo, 4);
  vInfo[0] := $C0 or APacketTag;
  vInfo[1] := AVersion;
  vInfo[2] := ASym;
  vInfo[3] := AAEAD;
  Result := RALHKDFDerive(rhkSHA256, AS2KKey, nil, vInfo, RALPGPAESKeySize(ASym));
end;

function RALPGPS2KArgon2(const AParams: TRALPGPArgon2; const APassphrase: TBytes;
  ALength: IntegerRAL): TBytes;
var
  vParams: TRALArgon2Params;
begin
  if (Length(AParams.Salt) <> 16) or (AParams.MemoryExp > PGP_ARGON2_MAX_MEMORY_EXP) or (AParams.Passes = 0) or (AParams.Passes > PGP_ARGON2_MAX_PASSES) or
    (AParams.Parallelism = 0) or ((Int64RAL(1) shl AParams.MemoryExp) < 8 * Int64RAL(AParams.Parallelism)) then
    raise ERALException.Create('invalid Argon2 S2K parameters');
  vParams := RALArgon2Params(ra2id, Cardinal(1) shl AParams.MemoryExp, AParams.Passes,
    AParams.Parallelism, ALength);
  Result := RALArgon2Hash(vParams, APassphrase, AParams.Salt);
end;

end.
