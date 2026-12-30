/// The cryptography of the ACME module, in pure Pascal: no OpenSSL library is needed.
unit RALACMECrypto;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  RALTypes, RALExceptions, RALRSA, RALASN1, RALBigInt, RALX509, RALACMECommon;

type
  { What the ACME client asks of cryptography: a key per account and per
    certificate (RSA 2048), RS256 signatures, the JWK and a certificate request. }
  TRALACMECrypto = class
  public
    { Days left of the first certificate of the PEM chain; raises when it does not
      belong to Key, does not cover every one of Domains, or is not valid yet. }
    function CertificateDays(const PEM: RawByteString; const Key: RawByteString;
      Domains: TStrings): Double;
    { A DER PKCS#10 certificate request signed by the PEM Key, with the first of
      Domains as the common name and all of them in subjectAltName. }
    function CSR(const Key: RawByteString; Domains: TStrings): RawByteString;
    /// A new RSA 2048 private key, as a PEM.
    function GenerateKey: RawByteString;
    { The JSON Web Key (RFC 7517) of the public half of the PEM Key, with its
      members in the order of the thumbprint (RFC 7638). }
    function JWK(const Key: RawByteString): string;
    /// The SHA-256 of Bytes.
    function SHA256(const Bytes: RawByteString): RawByteString;
    /// The RS256 (PKCS#1 v1.5, SHA-256) signature of Bytes with the PEM private Key.
    function Sign(const Key: RawByteString; const Bytes: RawByteString): RawByteString;
  end;

implementation

function ToBytes(const AValue: RawByteString): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(AValue));
  if Length(AValue) > 0 then
    Move(AValue[1], Result[0], Length(AValue));
end;

function ToRaw(const AValue: TBytes): RawByteString;
begin
  Result := '';
  SetLength(Result, Length(AValue));
  if Length(AValue) > 0 then
    Move(AValue[0], Result[1], Length(AValue));
end;

function LoadKey(const AKey: RawByteString): TRALRSAKey;
begin
  Result := TRALRSAKey.FromPEM(StringRAL(AKey));
  if not Result.IsPrivate then
  begin
    Result.Free;
    raise ERALException.Create('The ACME key must be a private key.');
  end;
end;

{ TRALACMECrypto }

function TRALACMECrypto.GenerateKey: RawByteString;
var
  vKey: TRALRSAKey;
begin
  vKey := TRALRSAKey.Generate(2048);
  try
    Result := RawByteString(vKey.PrivateKeyPEM);
  finally
    vKey.Free;
  end;
end;

function TRALACMECrypto.JWK(const Key: RawByteString): string;
var
  vKey: TRALRSAKey;
begin
  vKey := LoadKey(Key);
  try
    Result := '{"e":"' + Base64Url(ToRaw(BigToBytes(vKey.E))) +
      '","kty":"RSA","n":"' + Base64Url(ToRaw(BigToBytes(vKey.N))) + '"}';
  finally
    vKey.Free;
  end;
end;

function TRALACMECrypto.SHA256(const Bytes: RawByteString): RawByteString;
begin
  Result := ToRaw(RALSHA256Bytes(ToBytes(Bytes)));
end;

function TRALACMECrypto.Sign(const Key: RawByteString;
  const Bytes: RawByteString): RawByteString;
var
  vKey: TRALRSAKey;
begin
  vKey := LoadKey(Key);
  try
    Result := ToRaw(vKey.Sign(ToBytes(Bytes)));
  finally
    vKey.Free;
  end;
end;

function TRALACMECrypto.CSR(const Key: RawByteString; Domains: TStrings): RawByteString;
var
  vKey: TRALRSAKey;
  vNames, vExt, vInfo, vSig: TBytes;
  vInt: IntegerRAL;
begin
  if (Domains = nil) or (Domains.Count = 0) then
    raise ERALException.Create('A certificate request needs at least one domain.');
  vKey := LoadKey(Key);
  try
    // GeneralNames: [2] IMPLICIT dNSName for each domain
    SetLength(vNames, 0);
    for vInt := 0 to Domains.Count - 1 do
      vNames := DerConcat([vNames, DerImplicit(2, ToBytes(RawByteString(LowerCase(Domains[vInt]))))]);
    // extensionRequest { subjectAltName }
    vExt := DerSequence([DerSequence([
      DerOID('2.5.29.17'), DerOctetString(DerSequence([vNames]))])]);
    vInfo := DerSequence([
      DerIntegerValue(0),
      DerSequence([DerSet([DerSequence([DerOID('2.5.4.3'),
        DerUTF8String(StringRAL(LowerCase(Domains[0])))])])]),
      vKey.PublicKeyInfo,
      DerExplicit(0, DerSequence([DerOID('1.2.840.113549.1.9.14'), DerSet([vExt])]))]);
    vSig := vKey.Sign(vInfo);
    Result := ToRaw(DerSequence([
      vInfo,
      DerAlgorithm('1.2.840.113549.1.1.11', DerNull),
      DerBitString(vSig)]));
  finally
    vKey.Free;
  end;
end;

function TRALACMECrypto.CertificateDays(const PEM: RawByteString;
  const Key: RawByteString; Domains: TStrings): Double;
var
  vKey: TRALRSAKey;
  vCert: TRALX509Certificate;
  vInt, vHost: IntegerRAL;
  vFound: boolean;
  vNow: TDateTime;
begin
  vKey := LoadKey(Key);
  try
    vCert := TRALX509Certificate.FromPEM(StringRAL(PEM));
    try
      if not vCert.MatchesKey(vKey) then
        raise ERALException.Create('The certificate does not belong to the private key.');
      for vInt := 0 to Domains.Count - 1 do
      begin
        vFound := SameText(string(vCert.CommonName), string(Domains[vInt]));
        for vHost := 0 to vCert.HostNames.Count - 1 do
          if SameText(vCert.HostNames[vHost], Domains[vInt]) then
            vFound := True;
        if not vFound then
          raise ERALException.Create('The certificate does not cover ' + Domains[vInt] + '.');
      end;
      vNow := RALNowUTC;
      if vCert.NotBefore > vNow then
        raise ERALException.Create('The certificate is not valid yet.');
      Result := vCert.NotAfter - vNow;
    finally
      vCert.Free;
    end;
  finally
    vKey.Free;
  end;
end;

end.
