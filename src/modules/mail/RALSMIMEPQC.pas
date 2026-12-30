unit RALSMIMEPQC;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  RALTypes, RALASN1, RALX509, RALSMIME, RALPQCKeys, RALPQCX509;

/// A SignedData ContentInfo (DER) signed with ML-DSA or SLH-DSA (RFC 9882):
/// the digest of the content is SHA-512 and the signature covers the signed
/// attributes themselves. ACert holds the public key of AKey.
function RALCMSSignPQC(const AContent: TBytes; ACert: TRALX509Certificate;
  AKey: TRALPQCKey; const AChain: TRALBytesArray; ADetached: Boolean;
  ASigningTime: TDateTime = 0): TBytes;

/// An EnvelopedData (AES-256-CBC) or AuthEnvelopedData (AES-GCM) for ML-KEM
/// recipients (RFC 9629 KEMRecipientInfo, HKDF-SHA256 and AES-256 key wrap).
function RALCMSEncryptKEM(const AContent: TBytes; const ARecipients: array of TRALX509Certificate;
  ACipher: TRALSMIMECipher = smcAES256CBC): TBytes;
/// Decrypts a message made for the ML-KEM certificate ACert, whose private key is AKey.
function RALCMSDecryptKEM(const ACMS: TBytes; ACert: TRALX509Certificate; AKey: TRALPQCKey;
  out AAlgorithm: StringRAL): TBytes;

implementation

uses
  RALExceptions, RALHKDF, RALAESCore;

const
  OID_ORI_KEM = '1.2.840.113549.1.9.16.13.3';
  OID_HKDF_SHA256 = '1.2.840.113549.1.9.16.3.28';
  OID_AES256_WRAP = '2.16.840.1.101.3.4.1.45';
  KEK_LENGTH = 32;

type
  TRecipientList = class
    Certs: array of TRALX509Certificate;
  end;

  TKEMUnwrapContext = class
    Cert: TRALX509Certificate;
    Key: TRALPQCKey;
  end;

/// RFC 3394 AES key wrap; AData is a multiple of 8 bytes, at least 16.
function AESWrap(const AKEK, AData: TBytes): TBytes;
var
  vKey: TRALAESKey;
  vA, vB: array[0..15] of Byte;
  vR: TBytes;
  vN, vJ, vI: IntegerRAL;
  vT: UInt64;
  vK: IntegerRAL;
begin
  Result := nil;
  if not RALAESExpandKey(@AKEK[0], Length(AKEK), vKey) then
    raise ERALException.Create('Bad key wrap key');
  vN := Length(AData) div 8;
  vR := Copy(AData, 0, Length(AData));
  for vI := 0 to 7 do
    vA[vI] := $A6;
  for vJ := 0 to 5 do
    for vI := 1 to vN do
    begin
      Move(vR[(vI - 1) * 8], vA[8], 8);
      RALAESEncryptECB(vKey, @vA[0], @vB[0], 1);
      vT := UInt64(vN) * UInt64(vJ) + UInt64(vI);
      for vK := 0 to 7 do
        vA[vK] := vB[vK] xor Byte(vT shr (8 * (7 - vK)));
      Move(vB[8], vR[(vI - 1) * 8], 8);
    end;
  SetLength(Result, Length(AData) + 8);
  Move(vA[0], Result[0], 8);
  Move(vR[0], Result[8], Length(AData));
  RALAESWipe(vKey);
end;

/// RFC 3394 unwrap; raises when the integrity value is wrong.
function AESUnwrap(const AKEK, AWrapped: TBytes): TBytes;
var
  vKey: TRALAESKey;
  vA, vB: array[0..15] of Byte;
  vR: TBytes;
  vN, vJ, vI, vK: IntegerRAL;
  vT: UInt64;
  vOK: Boolean;
begin
  if (Length(AWrapped) < 24) or (Length(AWrapped) mod 8 <> 0) or
    not RALAESExpandKey(@AKEK[0], Length(AKEK), vKey) then
    raise ERALException.Create('Bad wrapped key');
  vN := Length(AWrapped) div 8 - 1;
  Move(AWrapped[0], vA[0], 8);
  SetLength(vR, vN * 8);
  Move(AWrapped[8], vR[0], vN * 8);
  for vJ := 5 downto 0 do
    for vI := vN downto 1 do
    begin
      vT := UInt64(vN) * UInt64(vJ) + UInt64(vI);
      for vK := 0 to 7 do
        vB[vK] := vA[vK] xor Byte(vT shr (8 * (7 - vK)));
      Move(vR[(vI - 1) * 8], vB[8], 8);
      RALAESDecryptECB(vKey, @vB[0], @vA[0], 1);
      Move(vA[8], vR[(vI - 1) * 8], 8);
    end;
  vOK := True;
  for vI := 0 to 7 do
    if vA[vI] <> $A6 then
      vOK := False;
  RALAESWipe(vKey);
  if not vOK then
    raise ERALException.Create('The key wrap check failed');
  Result := vR;
end;

/// The key encryption key: HKDF-SHA256 of the shared secret over CMSORIforKEMOtherInfo.
function DeriveKEK(const ASharedKey, AWrapAlg: TBytes): TBytes;
var
  vInfo: TBytes;
begin
  vInfo := DerSequence([AWrapAlg, DerIntegerValue(KEK_LENGTH)]);
  Result := RALHKDFDerive(rhkSHA256, ASharedKey, nil, vInfo, KEK_LENGTH);
end;

function WrapForRecipients(const AContentKey: TBytes; AContext: TObject): TBytes;
var
  vList: TRecipientList;
  vInt: IntegerRAL;
  vPub: TRALPQCKey;
  vSS, vCT, vKEK, vWrapAlg, vKem, vInfo: TBytes;
begin
  Result := nil;
  vList := TRecipientList(AContext);
  SetLength(Result, 0);
  vWrapAlg := DerAlgorithm(OID_AES256_WRAP, nil);
  for vInt := 0 to High(vList.Certs) do
  begin
    vPub := TRALPQCKey.FromPublicKeyInfo(vList.Certs[vInt].PublicKeyInfo);
    try
      if vPub.Kind <> pqkMLKEM then
        raise ERALException.Create('The recipient certificate does not hold an ML-KEM key');
      vPub.Encapsulate(vSS, vCT);
      vKem := DerAlgorithm(vPub.OID, nil);
    finally
      vPub.Free;
    end;
    vKEK := DeriveKEK(vSS, vWrapAlg);
    vInfo := DerSequence([
      DerIntegerValue(0),
      RALCMSIssuerAndSerial(vList.Certs[vInt].DER),
      vKem, DerOctetString(vCT),
      DerAlgorithm(OID_HKDF_SHA256, nil),
      DerIntegerValue(KEK_LENGTH), vWrapAlg,
      DerOctetString(AESWrap(vKEK, AContentKey))]);
    Result := DerConcat([Result, DerElement($A4, DerConcat([DerOID(OID_ORI_KEM), vInfo]))]);
  end;
end;

function RALCMSEncryptKEM(const AContent: TBytes; const ARecipients: array of TRALX509Certificate;
  ACipher: TRALSMIMECipher): TBytes;
var
  vList: TRecipientList;
  vInt: IntegerRAL;
begin
  vList := TRecipientList.Create;
  try
    SetLength(vList.Certs, Length(ARecipients));
    for vInt := 0 to High(ARecipients) do
      vList.Certs[vInt] := ARecipients[vInt];
    Result := RALCMSEncryptWith(AContent, {$IFDEF FPC}@{$ENDIF}WrapForRecipients, vList, ACipher);
  finally
    vList.Free;
  end;
end;

function UnwrapWithKEM(const ARecipientInfos: TBytes; AKeySize: IntegerRAL;
  AContext: TObject): TBytes;
var
  vCtx: TKEMUnwrapContext;
  vInfos, vOri, vKemri: TRALBytesArray;
  vInt: IntegerRAL;
  vSS, vKEK, vWrapAlg: TBytes;
  vKekLength: Int64RAL;
begin
  vCtx := TKEMUnwrapContext(AContext);
  vInfos := DerItems(ARecipientInfos, DerRoot(ARecipientInfos));
  for vInt := 0 to High(vInfos) do
  begin
    if vInfos[vInt][0] <> $A4 then
      Continue;
    vOri := DerItems(vInfos[vInt], DerRoot(vInfos[vInt]));
    if (Length(vOri) < 2) or (DerAsOID(vOri[0], DerRoot(vOri[0])) <> OID_ORI_KEM) then
      Continue;
    vKemri := DerItems(vOri[1], DerRoot(vOri[1]));
    if Length(vKemri) < 8 then
      Continue;
    if not RALCMSIdentifierMatches(vKemri[1], vCtx.Cert.DER) then
      Continue;
    vSS := vCtx.Key.Decapsulate(DerContent(vKemri[3], DerRoot(vKemri[3])));
    vKekLength := DerAsInt64(vKemri[5], DerRoot(vKemri[5]));
    vWrapAlg := vKemri[6];
    if (vKekLength <> KEK_LENGTH) or
      (DerAsOID(DerItems(vWrapAlg, DerRoot(vWrapAlg))[0], DerRoot(DerItems(vWrapAlg, DerRoot(vWrapAlg))[0])) <> OID_AES256_WRAP) then
      raise ERALException.Create('Unsupported key wrap');
    vKEK := RALHKDFDerive(rhkSHA256, vSS, nil, DerSequence([vWrapAlg, DerIntegerValue(KEK_LENGTH)]),
      KEK_LENGTH);
    Result := AESUnwrap(vKEK, DerContent(vKemri[7], DerRoot(vKemri[7])));
    if Length(Result) <> AKeySize then
      raise ERALException.Create('The content key has the wrong size');
    Exit;
  end;
  raise ERALException.Create('The message is not for this certificate');
end;

function RALCMSDecryptKEM(const ACMS: TBytes; ACert: TRALX509Certificate; AKey: TRALPQCKey;
  out AAlgorithm: StringRAL): TBytes;
var
  vCtx: TKEMUnwrapContext;
begin
  if (ACert = nil) or (AKey = nil) or not AKey.IsPrivate or (AKey.Kind <> pqkMLKEM) then
    raise ERALException.Create('The key is not an ML-KEM private key');
  vCtx := TKEMUnwrapContext.Create;
  try
    vCtx.Cert := ACert;
    vCtx.Key := AKey;
    Result := RALCMSDecryptWith(ACMS, {$IFDEF FPC}@{$ENDIF}UnwrapWithKEM, vCtx, AAlgorithm);
  finally
    vCtx.Free;
  end;
end;

function SignAttributes(const AData: TBytes; AContext: TObject): TBytes;
begin
  Result := TRALPQCKey(AContext).Sign(AData, nil);
end;

function RALCMSSignPQC(const AContent: TBytes; ACert: TRALX509Certificate;
  AKey: TRALPQCKey; const AChain: TRALBytesArray; ADetached: Boolean;
  ASigningTime: TDateTime): TBytes;
begin
  if (AKey = nil) or not AKey.IsPrivate then
    raise ERALException.Create('The signing key is not a private key');
  Result := RALCMSSignWith(AContent, ACert, RALPQCSignatureAlgorithm(AKey),
    '2.16.840.1.101.3.4.2.3', {$IFDEF FPC}@{$ENDIF}SignAttributes, AKey, AChain, ADetached, ASigningTime);
end;

end.
