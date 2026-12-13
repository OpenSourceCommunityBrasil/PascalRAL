/// X.509 certificates with post-quantum keys: ML-DSA and SLH-DSA signatures (RFC 9881, RFC 9909) and ML-KEM subject keys (RFC 9935).
unit RALPQCX509;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{ Linking this unit teaches RALX509 the signature algorithms of ML-DSA and
  SLH-DSA, so TRALX509Certificate.VerifySignatureBy and IsSelfSigned judge
  certificates signed by them. The signature AlgorithmIdentifier has no
  parameters and the context of the signature is empty (RFC 9881 section 4). }

interface

uses
  Classes, SysUtils,
  RALExceptions, RALTypes, RALTools, RALASN1, RALX509, RALPQCKeys;

/// The AlgorithmIdentifier of the signature of a signing key (ML-DSA or SLH-DSA).
function RALPQCSignatureAlgorithm(AKey: TRALPQCKey): TBytes;

{ Builds a certificate for ASubjectKey (any post-quantum key: the public half
  is used) and returns its DER. With AIssuer and AIssuerKey nil it is
  self-signed and ASubjectKey must be a signing key (ML-DSA or SLH-DSA);
  otherwise AIssuerKey signs it and AIssuer names the issuer. An ML-KEM subject
  gets keyEncipherment, a signing one digitalSignature (a CA adds keyCertSign
  and cRLSign). }
function RALCreateCertificatePQC(ASubjectKey: TRALPQCKey; const ACommonName: StringRAL;
  AHostNames: TStrings; ANotBeforeUTC, ANotAfterUTC: TDateTime;
  AIssuer: TRALX509Certificate = nil; AIssuerKey: TRALPQCKey = nil;
  AIsCA: boolean = False): TBytes;

implementation

function CheckSignature(const ASubjectPublicKeyInfo, AData, ASignature: TBytes): boolean;
var
  vKey: TRALPQCKey;
begin
  Result := False;
  vKey := TRALPQCKey.FromPublicKeyInfo(ASubjectPublicKeyInfo);
  try
    if vKey.Kind = pqkMLKEM then
      Exit;
    Result := vKey.Verify(AData, ASignature, nil);
  finally
    vKey.Free;
  end;
end;

function RALPQCSignatureAlgorithm(AKey: TRALPQCKey): TBytes;
begin
  if (AKey = nil) or (AKey.Kind = pqkMLKEM) then
    raise ERALException.Create('The key does not sign');
  Result := DerAlgorithm(AKey.OID, nil);
end;

function RALCreateCertificatePQC(ASubjectKey: TRALPQCKey; const ACommonName: StringRAL;
  AHostNames: TStrings; ANotBeforeUTC, ANotAfterUTC: TDateTime;
  AIssuer: TRALX509Certificate; AIssuerKey: TRALPQCKey; AIsCA: boolean): TBytes;
var
  vSigner: TRALPQCKey;
  vSigAlg, vTBS: TBytes;
  vKU: Cardinal;
begin
  if ASubjectKey = nil then
    raise ERALX509.Create('No key');
  if AIssuer = nil then
    vSigner := ASubjectKey
  else
    vSigner := AIssuerKey;
  if (vSigner = nil) or not vSigner.IsPrivate then
    raise ERALX509.Create('The signing key is not a private key');
  if (AIssuer <> nil) and not RALSameBytes(AIssuer.PublicKeyInfo, vSigner.PublicKeyInfo) then
    raise ERALX509.Create('The issuer key does not match the issuer certificate');

  vSigAlg := RALPQCSignatureAlgorithm(vSigner);
  if ASubjectKey.Kind = pqkMLKEM then
    vKU := RAL_KU_KEY_ENCIPHERMENT
  else if AIsCA then
    vKU := RAL_KU_DIGITAL_SIGNATURE or RAL_KU_KEY_CERT_SIGN or RAL_KU_CRL_SIGN
  else
    vKU := RAL_KU_DIGITAL_SIGNATURE;

  vTBS := RALBuildTBSCertificate(ASubjectKey.PublicKeyInfo, ACommonName, AHostNames,
    ANotBeforeUTC, ANotAfterUTC, AIssuer, vSigAlg, AIsCA, vKU);
  Result := RALAssembleCertificate(vTBS, vSigAlg, vSigner.Sign(vTBS, nil));
end;

procedure RegisterAll;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to 2 do
    RALRegisterX509Signature(TRALPQCKey.OIDOf(pqkMLDSA, vInt), CheckSignature);
  for vInt := 0 to 11 do
    RALRegisterX509Signature(TRALPQCKey.OIDOf(pqkSLHDSA, vInt), CheckSignature);
end;

procedure UnregisterAll;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to 2 do
    RALUnregisterX509Signature(TRALPQCKey.OIDOf(pqkMLDSA, vInt));
  for vInt := 0 to 11 do
    RALUnregisterX509Signature(TRALPQCKey.OIDOf(pqkSLHDSA, vInt));
end;

initialization
  RegisterAll;

finalization
  UnregisterAll;

end.
