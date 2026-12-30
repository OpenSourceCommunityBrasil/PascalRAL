{ X.509 certificates in Pascal: build one (self-signed or signed by another),
  read one back, and pack a certificate and its key into PKCS#12 (.pfx). }
unit RALX509;

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{$I ..\core\PascalRAL.inc}

{ The certificate built here is the one a development server or a private
  service wants when nobody runs a CA: a leaf (basicConstraints cA FALSE),
  keyUsage digitalSignature + keyEncipherment, extKeyUsage serverAuth, the host
  names and addresses in subjectAltName, and the key identifiers. That is the
  recipe of the ASP.NET Core development certificate, which is the proven
  answer to "which self-signed certificate do OpenSSL, SChannel, Chrome and
  Firefox all accept once trusted": a self-signed certificate that says cA
  TRUE is refused by Firefox as a server certificate, and one without
  subjectAltName by every current browser.

  The PKCS#12 is what OpenSSL 3 writes by default - PBES2 with PBKDF2-HMAC-
  SHA256 and AES-256-CBC for both bags, and an HMAC-SHA256 MAC keyed by the
  PKCS#12 KDF. The SChannel reads it from Windows 10 1709 and Server 2019 on;
  older Windows only read the legacy 3DES/RC2 files, which are not written. }

interface

uses
  Classes, SysUtils, SyncObjs,
  RALExceptions, RALErrorCodes, RALTypes, RALTools, RALBigInt, RALASN1, RALRSA,
  RALHashBase, RALSHA2_32, RALAESCore;

const
  /// commonName (CN).
  OID_COMMON_NAME = '2.5.4.3';
  /// organizationName (O).
  OID_ORGANIZATION = '2.5.4.10';
  /// The subjectKeyIdentifier extension.
  OID_SUBJECT_KEY_ID = '2.5.29.14';
  /// The keyUsage extension.
  OID_KEY_USAGE = '2.5.29.15';
  /// The subjectAltName extension.
  OID_SUBJECT_ALT_NAME = '2.5.29.17';
  /// The basicConstraints extension.
  OID_BASIC_CONSTRAINTS = '2.5.29.19';
  /// The authorityKeyIdentifier extension.
  OID_AUTHORITY_KEY_ID = '2.5.29.35';
  /// The extKeyUsage extension.
  OID_EXT_KEY_USAGE = '2.5.29.37';
  /// The serverAuth key purpose.
  OID_SERVER_AUTH = '1.3.6.1.5.5.7.3.1';

  /// KeyUsage bits (RFC 5280 4.2.1.3)
  RAL_KU_DIGITAL_SIGNATURE = $01;
  /// keyEncipherment.
  RAL_KU_KEY_ENCIPHERMENT = $04;
  /// keyCertSign.
  RAL_KU_KEY_CERT_SIGN = $20;
  /// cRLSign.
  RAL_KU_CRL_SIGN = $40;

  /// PBKDF2 and MAC rounds of a PKCS#12 written.
  RALPKCS12DefaultIterations = 2048;

type
  /// Error reading or building a certificate.
  ERALX509 = class(ERALException);

  /// A certificate read from DER or PEM. Dates are UTC
  TRALX509Certificate = class
  private
    FAuthorityKeyId: TBytes;
    FCommonName: StringRAL;
    FDER: TBytes;
    /// The DNS names and IP addresses of subjectAltName.
    FHostNames: TStringList;
    FIsCA: boolean;
    FIssuer: StringRAL;
    /// The DER of the issuer name.
    FIssuerDER: TBytes;
    FNotAfter: TDateTime;
    FNotBefore: TDateTime;
    FPublicKeyInfo: TBytes;
    FPublicKeyOID: StringRAL;
    FSerial: TBytes;
    /// The signature, without the unused-bits byte.
    FSignature: TBytes;
    FSignatureOID: StringRAL;
    FSubject: StringRAL;
    /// The DER of the subject name.
    FSubjectDER: TBytes;
    FSubjectKeyId: TBytes;
    /// The DER of the signed part (tbsCertificate).
    FTBS: TBytes;

    function GetHostNames: TStrings;
    /// Reads every field out of the DER.
    procedure Parse;
    /// Reads the extensions RAL uses: key identifiers, basicConstraints, subjectAltName.
    procedure ParseExtensions(const AData: TBytes; const AExts: TRALASN1Element);
  public
    /// Reads a DER certificate; raises ERALX509 when it does not parse.
    constructor Create(const ADER: TBytes);
    destructor Destroy; override;

    /// SHA-1 of the DER, the "thumbprint" of Windows (certificate store, netsh)
    function FingerprintSHA1: StringRAL;
    { SHA-256 of the DER, uppercase hex without separators - the format of
      TRALCertInfo.Fingerprint and of SSL.Pins. }
    function FingerprintSHA256: StringRAL;
    /// PEM or DER, told apart by the content
    class function FromFile(const AFileName: string): TRALX509Certificate;
    /// the first certificate of a PEM text (a chain file starts with the leaf)
    class function FromPEM(const APEM: StringRAL): TRALX509Certificate;
    /// issuer and subject are the same name
    function IsSelfIssued: boolean;
    { self-issued and signed by its own key. For an RSA key the signature is
      checked; for another key type (EC) the key identifiers decide. }
    function IsSelfSigned: boolean;
    /// NotBefore <= AWhenUTC <= NotAfter
    function IsValidAt(AWhenUTC: TDateTime): boolean;
    /// whether AKey is the key of this certificate
    function MatchesKey(AKey: TRALRSAKey): boolean;
    /// the RSA public key, a new object the caller frees; nil when not RSA
    function PublicKey: TRALRSAKey;
    /// The certificate in PEM.
    function ToPEM: StringRAL;
    /// whether AIssuerKey produced the signature (RSA with SHA-1/256/384/512)
    function VerifySignature(AIssuerKey: TRALRSAKey): boolean;
    { whether the key of a SubjectPublicKeyInfo produced the signature: RSA, or
      any algorithm registered with RALRegisterX509Signature (the
      post-quantum ones of RALPQCX509) }
    function VerifySignatureBy(const AIssuerPublicKeyInfo: TBytes): boolean;

    /// The authorityKeyIdentifier, empty when absent.
    property AuthorityKeyId: TBytes read FAuthorityKeyId;
    /// The first CN of the subject.
    property CommonName: StringRAL read FCommonName;
    /// The certificate as read.
    property DER: TBytes read FDER;
    /// subjectAltName: DNS names as they are, IP addresses as text
    property HostNames: TStrings read GetHostNames;
    /// Whether basicConstraints says cA TRUE.
    property IsCA: boolean read FIsCA;
    /// 'CN=..., O=...' in the order of the certificate
    property Issuer: StringRAL read FIssuer;
    /// End of validity, in UTC.
    property NotAfter: TDateTime read FNotAfter;
    /// Start of validity, in UTC.
    property NotBefore: TDateTime read FNotBefore;
    /// The OID of the public key algorithm.
    property PublicKeyAlgorithm: StringRAL read FPublicKeyOID;
    /// The DER SubjectPublicKeyInfo.
    property PublicKeyInfo: TBytes read FPublicKeyInfo;
    /// The serial number bytes.
    property SerialNumber: TBytes read FSerial;
    /// The OID of the signature algorithm.
    property SignatureAlgorithm: StringRAL read FSignatureOID;
    /// The subject as text ('CN=a, O=b').
    property Subject: StringRAL read FSubject;
    /// The subjectKeyIdentifier, empty when absent.
    property SubjectKeyId: TBytes read FSubjectKeyId;
  end;

type
  { Checks a signature: the SubjectPublicKeyInfo of the signer, the signed bytes
    and the signature (without the unused-bits byte). }
  TRALX509SignatureCheck = function(const ASubjectPublicKeyInfo, AData,
    ASignature: TBytes): boolean;

{ Teaches certificates a signature algorithm by its OID: used by
  VerifySignatureBy and IsSelfSigned. }
procedure RALRegisterX509Signature(const AOID: StringRAL; ACheck: TRALX509SignatureCheck);
/// Removes an algorithm registered by RALRegisterX509Signature.
procedure RALUnregisterX509Signature(const AOID: StringRAL);
/// Whether a signature algorithm OID was registered.
function RALX509SignatureKnown(const AOID: StringRAL): boolean;
/// Checks a signature by an algorithm registered with RALRegisterX509Signature
/// (False when the algorithm is unknown or the signature does not verify).
function RALX509VerifyRegistered(const AOID: StringRAL; const ASubjectPublicKeyInfo,
  AData, ASignature: TBytes): boolean;

{ The to-be-signed part of a certificate for any key: ASubjectPublicKeyInfo is
  the subject's SubjectPublicKeyInfo, ASignatureAlgorithm the AlgorithmIdentifier
  of the signature (it is written in the certificate too), AKeyUsage the
  keyUsage bits (0: the RSA default). With AIssuer nil the certificate is
  self-issued. Sign the result and join the pieces with RALAssembleCertificate. }
function RALBuildTBSCertificate(const ASubjectPublicKeyInfo: TBytes;
  const ACommonName: StringRAL; AHostNames: TStrings; ANotBeforeUTC,
  ANotAfterUTC: TDateTime; AIssuer: TRALX509Certificate;
  const ASignatureAlgorithm: TBytes; AIsCA: boolean; AKeyUsage: Cardinal = 0): TBytes;
/// The DER of a certificate from its signed part, the same algorithm identifier and the signature.
function RALAssembleCertificate(const ATBS, ASignatureAlgorithm,
  ASignature: TBytes): TBytes;

{ Builds a certificate for ASubjectKey and returns its DER. AHostNames go to
  subjectAltName: an IPv4 or IPv6 address as an iPAddress, anything else as a
  dNSName ('DNS:' and 'IP:' prefixes force the kind). With AIssuer and
  AIssuerKey nil the certificate is self-signed; otherwise AIssuerKey signs
  it and AIssuer names the issuer. AIsCA makes a CA (cA TRUE, keyCertSign). }
function RALCreateCertificate(ASubjectKey: TRALRSAKey; const ACommonName: StringRAL;
  AHostNames: TStrings; ANotBeforeUTC, ANotAfterUTC: TDateTime;
  AIssuer: TRALX509Certificate = nil; AIssuerKey: TRALRSAKey = nil;
  AIsCA: boolean = False): TBytes;

/// the certificate and its key in PKCS#12, encrypted with APassword
function RALCreatePKCS12(const ACertDER: TBytes; AKey: TRALRSAKey;
  const APassword: StringRAL; const AFriendlyName: StringRAL = '';
  AIterations: IntegerRAL = RALPKCS12DefaultIterations): TBytes;

/// 'AB:CD:...' from 'ABCD...' (any separator or case in the input)
function RALFormatFingerprint(const AHex: StringRAL; const ASeparator: StringRAL = ':'): StringRAL;
/// uppercase hex of bytes, no separator
function RALBytesToHex(const AValue: TBytes): StringRAL;

/// the 4 or 16 bytes of an IPv4 or IPv6 address in text; False when it is not one
function RALParseIPAddress(const AText: StringRAL; out AAddress: TBytes): boolean;
/// the text of 4 or 16 address bytes (IPv6 in the RFC 5952 form)
function RALFormatIPAddress(const AAddress: TBytes): StringRAL;

/// UTC now
function RALNowUTC: TDateTime;

/// the whole content of a file
function RALReadFileBytes(const AFileName: string): TBytes;
/// writes the file at once, replacing it
procedure RALWriteFileBytes(const AFileName: string; const AData: TBytes);
/// The bytes of a string, as they are.
function RALStringToBytes(const AValue: StringRAL): TBytes;
/// A string holding the bytes, as they are.
function RALBytesToString(const AValue: TBytes): StringRAL;

{ the pieces of PKCS#12, public for the tests that check them against the
  published vectors }

/// PBKDF2 with HMAC-SHA256 (RFC 8018 5.2)
function RALPBKDF2SHA256(const APassword, ASalt: TBytes; AIterations,
  AKeyLength: IntegerRAL): TBytes;
{ the key derivation of PKCS#12 (RFC 7292 B.2) with SHA-256; APassword is
  the BMPString with its two zero bytes at the end. }
function RALPKCS12KDFSHA256(const APassword, ASalt: TBytes; AID: Byte;
  AIterations, AKeyLength: IntegerRAL): TBytes;
/// AES-256-CBC with PKCS#7 padding
function RALAES256CBCEncrypt(const AKey, AIV, AData: TBytes): TBytes;

implementation

const
  /// PKCS#7 data.
  OID_PKCS7_DATA = '1.2.840.113549.1.7.1';
  /// PKCS#7 encryptedData.
  OID_PKCS7_ENCRYPTED_DATA = '1.2.840.113549.1.7.6';
  /// The PKCS#12 pkcs8ShroudedKeyBag.
  OID_PKCS12_KEY_BAG_SHROUDED = '1.2.840.113549.1.12.10.1.2';
  /// The PKCS#12 certBag.
  OID_PKCS12_CERT_BAG = '1.2.840.113549.1.12.10.1.3';
  /// The x509Certificate type of a certBag.
  OID_PKCS9_X509_CERT = '1.2.840.113549.1.9.22.1';
  /// The friendlyName attribute.
  OID_PKCS9_FRIENDLY_NAME = '1.2.840.113549.1.9.20';
  /// The localKeyId attribute.
  OID_PKCS9_LOCAL_KEY_ID = '1.2.840.113549.1.9.21';
  /// PBES2 (RFC 8018).
  OID_PBES2 = '1.2.840.113549.1.5.13';
  /// PBKDF2 (RFC 8018).
  OID_PBKDF2 = '1.2.840.113549.1.5.12';
  /// HMAC with SHA-256.
  OID_HMAC_SHA256 = '1.2.840.113549.2.9';
  /// AES-256 in CBC mode.
  OID_AES256_CBC = '2.16.840.1.101.3.4.1.42';

{ general helpers }

function RALNowUTC: TDateTime;
begin
  Result := RALDateTimeToGMT(Now);
end;

function RALReadFileBytes(const AFileName: string): TBytes;
var
  vStream: TFileStream;
begin
  Result := nil;
  vStream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, vStream.Size);
    if vStream.Size > 0 then
      vStream.ReadBuffer(Result[0], vStream.Size);
  finally
    vStream.Free;
  end;
end;

procedure RALWriteFileBytes(const AFileName: string; const AData: TBytes);
var
  vStream: TFileStream;
begin
  vStream := TFileStream.Create(AFileName, fmCreate);
  try
    if Length(AData) > 0 then
      vStream.WriteBuffer(AData[0], Length(AData));
  finally
    vStream.Free;
  end;
end;

function RALStringToBytes(const AValue: StringRAL): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(AValue));
  if Length(AValue) > 0 then
    Move(AValue[POSINISTR], Result[0], Length(AValue));
end;

function RALBytesToString(const AValue: TBytes): StringRAL;
begin
  Result := '';
  SetLength(Result, Length(AValue));
  if Length(AValue) > 0 then
    Move(AValue[0], Result[POSINISTR], Length(AValue));
end;

function RALBytesToHex(const AValue: TBytes): StringRAL;
const
  cHex: array[0..15] of AnsiChar = '0123456789ABCDEF';
var
  vInt: IntegerRAL;
begin
  Result := '';
  SetLength(Result, Length(AValue) * 2);
  for vInt := 0 to High(AValue) do
  begin
    Result[vInt * 2 + POSINISTR] := cHex[AValue[vInt] shr 4];
    Result[vInt * 2 + 1 + POSINISTR] := cHex[AValue[vInt] and $F];
  end;
end;

function RALFormatFingerprint(const AHex: StringRAL; const ASeparator: StringRAL): StringRAL;
var
  vDigits: StringRAL;
  vInt, vLen: IntegerRAL;
  vChar: AnsiChar;
begin
  SetLength(vDigits, Length(AHex));
  vLen := 0;
  for vInt := POSINISTR to Length(AHex) - 1 + POSINISTR do
  begin
    vChar := AHex[vInt];
    if (vChar >= 'a') and (vChar <= 'f') then
      vChar := AnsiChar(Ord(vChar) - 32);
    if ((vChar >= '0') and (vChar <= '9')) or ((vChar >= 'A') and (vChar <= 'F')) then
    begin
      vDigits[vLen + POSINISTR] := vChar;
      Inc(vLen);
    end;
  end;
  SetLength(vDigits, vLen);

  Result := '';
  vInt := 1;
  while vInt <= Length(vDigits) do
  begin
    if Result <> '' then
      Result := Result + ASeparator;
    Result := Result + Copy(vDigits, vInt, 2);
    Inc(vInt, 2);
  end;
end;

{ IP addresses }

/// Whether AText is a dotted IPv4 address; AAddress gets its 4 bytes.
function ParseIPv4(const AText: StringRAL; out AAddress: TBytes): boolean;
var
  vParts: IntegerRAL;
  vValue, vDigits, vInt: IntegerRAL;
  vChar: AnsiChar;
begin
  Result := False;
  SetLength(AAddress, 4);
  vParts := 0;
  vValue := 0;
  vDigits := 0;
  for vInt := POSINISTR to Length(AText) - 1 + POSINISTR do
  begin
    vChar := AText[vInt];
    if (vChar >= '0') and (vChar <= '9') then
    begin
      vValue := vValue * 10 + Ord(vChar) - Ord('0');
      Inc(vDigits);
      if (vValue > 255) or (vDigits > 3) then
        Exit;
    end
    else if vChar = '.' then
    begin
      if (vDigits = 0) or (vParts >= 3) then
        Exit;
      AAddress[vParts] := vValue;
      Inc(vParts);
      vValue := 0;
      vDigits := 0;
    end
    else
      Exit;
  end;
  if (vDigits = 0) or (vParts <> 3) then
    Exit;
  AAddress[3] := vValue;
  Result := True;
end;

/// Whether AText is an IPv6 address; AAddress gets its 16 bytes.
function ParseIPv6(AText: StringRAL; out AAddress: TBytes): boolean;
var
  vGroups: array[0..7] of Word;
  vCount, vGap, vInt, vDigits, vValue, vTail, vPos: IntegerRAL;
  vChar: AnsiChar;
  vV4: TBytes;
  vTailText: StringRAL;
  vLastColon: IntegerRAL;
begin
  Result := False;
  SetLength(AAddress, 16);

  { brackets and a zone ('fe80::1%eth0') are not part of the address }
  if (Length(AText) > 2) and (AText[POSINISTR] = '[') and
    (AText[Length(AText) - 1 + POSINISTR] = ']') then
    AText := Copy(AText, 2, Length(AText) - 2);
  vPos := Pos('%', string(AText));
  if vPos > 0 then
    AText := Copy(AText, 1, vPos - 1);
  if Pos(':', string(AText)) = 0 then
    Exit;

  { an IPv4 tail ('::ffff:1.2.3.4') takes the last two groups }
  vTail := 0;
  vLastColon := 0;
  for vInt := 1 to Length(AText) do
    if AText[vInt - 1 + POSINISTR] = ':' then
      vLastColon := vInt;
  vTailText := Copy(AText, vLastColon + 1, Length(AText));
  if Pos('.', string(vTailText)) > 0 then
  begin
    if not ParseIPv4(vTailText, vV4) then
      Exit;
    AText := Copy(AText, 1, vLastColon) + '0:0';
    vTail := 1;
  end;

  vCount := 0;
  vGap := -1;
  vValue := 0;
  vDigits := 0;
  vInt := 1;
  while vInt <= Length(AText) do
  begin
    vChar := AText[vInt - 1 + POSINISTR];
    if vChar = ':' then
    begin
      if (vInt < Length(AText)) and (AText[vInt + POSINISTR] = ':') then
      begin
        { '::' - once only }
        if vGap >= 0 then
          Exit;
        if vDigits > 0 then
        begin
          if vCount >= 8 then
            Exit;
          vGroups[vCount] := vValue;
          Inc(vCount);
        end
        else if vInt <> 1 then
          Exit;
        vGap := vCount;
        vValue := 0;
        vDigits := 0;
        Inc(vInt, 2);
        Continue;
      end;
      if vDigits = 0 then
        Exit;
      if vCount >= 8 then
        Exit;
      vGroups[vCount] := vValue;
      Inc(vCount);
      vValue := 0;
      vDigits := 0;
    end
    else
    begin
      case vChar of
        '0'..'9': vValue := vValue * 16 + Ord(vChar) - Ord('0');
        'a'..'f': vValue := vValue * 16 + Ord(vChar) - Ord('a') + 10;
        'A'..'F': vValue := vValue * 16 + Ord(vChar) - Ord('A') + 10;
      else
        Exit;
      end;
      Inc(vDigits);
      if vDigits > 4 then
        Exit;
    end;
    Inc(vInt);
  end;
  if vDigits > 0 then
  begin
    if vCount >= 8 then
      Exit;
    vGroups[vCount] := vValue;
    Inc(vCount);
  end
  else if (vGap < 0) or (vGap <> vCount) then
    Exit;

  if vGap >= 0 then
  begin
    if vCount >= 8 then
      Exit;
    { move the groups after the gap to the end, zeros in between }
    for vInt := vCount - 1 downto vGap do
      vGroups[vInt + 8 - vCount] := vGroups[vInt];
    for vInt := vGap to vGap + 8 - vCount - 1 do
      vGroups[vInt] := 0;
  end
  else if vCount <> 8 then
    Exit;

  for vInt := 0 to 7 do
  begin
    AAddress[vInt * 2] := vGroups[vInt] shr 8;
    AAddress[vInt * 2 + 1] := vGroups[vInt] and $FF;
  end;
  if vTail = 1 then
    Move(vV4[0], AAddress[12], 4);
  Result := True;
end;

function RALParseIPAddress(const AText: StringRAL; out AAddress: TBytes): boolean;
begin
  Result := ParseIPv4(AText, AAddress) or ParseIPv6(AText, AAddress);
  if not Result then
    AAddress := nil;
end;

function RALFormatIPAddress(const AAddress: TBytes): StringRAL;
var
  vGroups: array[0..7] of Word;
  vInt, vBestStart, vBestLen, vStart, vLen: IntegerRAL;
begin
  if Length(AAddress) = 4 then
  begin
    Result := StringRAL(Format('%d.%d.%d.%d', [AAddress[0], AAddress[1],
      AAddress[2], AAddress[3]]));
    Exit;
  end;
  if Length(AAddress) <> 16 then
  begin
    Result := RALBytesToHex(AAddress);
    Exit;
  end;

  for vInt := 0 to 7 do
    vGroups[vInt] := (Word(AAddress[vInt * 2]) shl 8) or AAddress[vInt * 2 + 1];

  { an IPv4-mapped address keeps its IPv4 text (RFC 5952 5) }
  if (vGroups[0] = 0) and (vGroups[1] = 0) and (vGroups[2] = 0) and
    (vGroups[3] = 0) and (vGroups[4] = 0) and (vGroups[5] = $FFFF) then
  begin
    Result := StringRAL(Format('::ffff:%d.%d.%d.%d', [AAddress[12], AAddress[13],
      AAddress[14], AAddress[15]]));
    Exit;
  end;

  { RFC 5952: the longest run of two or more zero groups becomes '::' }
  vBestStart := -1;
  vBestLen := 0;
  vInt := 0;
  while vInt < 8 do
  begin
    if vGroups[vInt] = 0 then
    begin
      vStart := vInt;
      while (vInt < 8) and (vGroups[vInt] = 0) do
        Inc(vInt);
      vLen := vInt - vStart;
      if (vLen > vBestLen) and (vLen >= 2) then
      begin
        vBestStart := vStart;
        vBestLen := vLen;
      end;
    end
    else
      Inc(vInt);
  end;

  Result := '';
  vInt := 0;
  while vInt < 8 do
  begin
    if vInt = vBestStart then
    begin
      Result := Result + '::';
      Inc(vInt, vBestLen);
      Continue;
    end;
    if (Result <> '') and (Result[Length(Result) - 1 + POSINISTR] <> ':') then
      Result := Result + ':';
    Result := Result + StringRAL(LowerCase(IntToHex(vGroups[vInt], 1)));
    Inc(vInt);
  end;
end;

{ names }

/// The short name of a name attribute (CN, O, OU...), or the OID itself.
function OIDShortName(const AOID: StringRAL): StringRAL;
begin
  if AOID = '2.5.4.3' then
    Result := 'CN'
  else if AOID = '2.5.4.6' then
    Result := 'C'
  else if AOID = '2.5.4.7' then
    Result := 'L'
  else if AOID = '2.5.4.8' then
    Result := 'ST'
  else if AOID = '2.5.4.10' then
    Result := 'O'
  else if AOID = '2.5.4.11' then
    Result := 'OU'
  else if AOID = '1.2.840.113549.1.9.1' then
    Result := 'E'
  else
    Result := AOID;
end;

/// 'CN=a, O=b' and the first CN.
procedure ReadName(const AData: TBytes; const AName: TRALASN1Element;
  out AText, ACommonName: StringRAL);
var
  vRDN, vAttr, vItem: TRALASN1Element;
  vPos, vAttrPos: IntegerRAL;
  vOID, vValue: StringRAL;
begin
  AText := '';
  ACommonName := '';
  vPos := AName.ContentStart;
  while vPos < AName.Next do
  begin
    vRDN := DerExpect(AData, vPos, ASN1_SET, AName.Next);
    vAttrPos := vRDN.ContentStart;
    while vAttrPos < vRDN.Next do
    begin
      vAttr := DerExpect(AData, vAttrPos, ASN1_SEQUENCE, vRDN.Next);
      vItem := DerChildren(AData, vAttr);
      vOID := DerAsOID(AData, vItem);
      vItem := DerRead(AData, vItem.Next, vAttr.Next);
      vValue := DerAsString(AData, vItem);
      if AText <> '' then
        AText := AText + ', ';
      AText := AText + OIDShortName(vOID) + '=' + vValue;
      if (vOID = OID_COMMON_NAME) and (ACommonName = '') then
        ACommonName := vValue;
      vAttrPos := vAttr.Next;
    end;
    vPos := vRDN.Next;
  end;
end;

{ TRALX509Certificate }

constructor TRALX509Certificate.Create(const ADER: TBytes);
begin
  inherited Create;
  FHostNames := TStringList.Create;
  FDER := Copy(ADER, 0, Length(ADER));
  Parse;
end;

destructor TRALX509Certificate.Destroy;
begin
  FHostNames.Free;
  inherited;
end;

class function TRALX509Certificate.FromPEM(const APEM: StringRAL): TRALX509Certificate;
var
  vDER: TBytes;
begin
  vDER := PemDecode(APEM, 'CERTIFICATE');
  if vDER = nil then
    raise ERALX509.Create(ecX509NoCertificate);
  Result := TRALX509Certificate.Create(vDER);
end;

class function TRALX509Certificate.FromFile(const AFileName: string): TRALX509Certificate;
var
  vData: TBytes;
begin
  vData := RALReadFileBytes(AFileName);
  if IsPem(RALBytesToString(vData)) then
    Result := FromPEM(RALBytesToString(vData))
  else
    Result := TRALX509Certificate.Create(vData);
end;

procedure TRALX509Certificate.Parse;
var
  vCert, vTBS, vItem, vAlg, vValidity, vSPKI: TRALASN1Element;
  vIssuerCN: StringRAL;
begin
  try
    vCert := DerRoot(FDER);
    if vCert.Tag <> ASN1_SEQUENCE then
      raise ERALX509.Create(ecX509Invalid);

    vTBS := DerExpect(FDER, vCert.ContentStart, ASN1_SEQUENCE, vCert.Next);
    FTBS := DerBytes(FDER, vTBS);
    vAlg := DerExpect(FDER, vTBS.Next, ASN1_SEQUENCE, vCert.Next);
    FSignatureOID := DerAsOID(FDER, DerChildren(FDER, vAlg));
    vItem := DerExpect(FDER, vAlg.Next, ASN1_BIT_STRING, vCert.Next);
    FSignature := DerAsBitString(FDER, vItem);

    { tbsCertificate }
    vItem := DerChildren(FDER, vTBS);
    if vItem.Tag = ASN1_CONTEXT_CONSTRUCTED then
      vItem := DerRead(FDER, vItem.Next, vTBS.Next);
    if vItem.Tag <> ASN1_INTEGER then
      raise ERALX509.Create(ecX509Invalid);
    FSerial := DerContent(FDER, vItem);

    vItem := DerExpect(FDER, vItem.Next, ASN1_SEQUENCE, vTBS.Next);
    vItem := DerExpect(FDER, vItem.Next, ASN1_SEQUENCE, vTBS.Next);
    FIssuerDER := DerBytes(FDER, vItem);
    ReadName(FDER, vItem, FIssuer, vIssuerCN);

    vValidity := DerExpect(FDER, vItem.Next, ASN1_SEQUENCE, vTBS.Next);
    vItem := DerChildren(FDER, vValidity);
    FNotBefore := DerAsTime(FDER, vItem);
    vItem := DerRead(FDER, vItem.Next, vValidity.Next);
    FNotAfter := DerAsTime(FDER, vItem);

    vItem := DerExpect(FDER, vValidity.Next, ASN1_SEQUENCE, vTBS.Next);
    FSubjectDER := DerBytes(FDER, vItem);
    ReadName(FDER, vItem, FSubject, FCommonName);

    vSPKI := DerExpect(FDER, vItem.Next, ASN1_SEQUENCE, vTBS.Next);
    FPublicKeyInfo := DerBytes(FDER, vSPKI);
    FPublicKeyOID := DerAsOID(FDER, DerChildren(FDER,
      DerExpect(FDER, vSPKI.ContentStart, ASN1_SEQUENCE, vSPKI.Next)));

    { issuerUniqueID [1], subjectUniqueID [2], extensions [3] }
    vItem.Next := vSPKI.Next;
    while vItem.Next < vTBS.Next do
    begin
      vItem := DerRead(FDER, vItem.Next, vTBS.Next);
      if vItem.Tag = ASN1_CONTEXT_CONSTRUCTED or 3 then
        ParseExtensions(FDER, DerExpect(FDER, vItem.ContentStart, ASN1_SEQUENCE,
          vItem.Next));
    end;
  except
    on E: ERALX509 do
      raise;
    on E: Exception do
      raise ERALX509.CreateFmt(ecX509InvalidDetail, [E.Message]);
  end;
end;

procedure TRALX509Certificate.ParseExtensions(const AData: TBytes;
  const AExts: TRALASN1Element);
var
  vExt, vItem, vValue, vName, vInner: TRALASN1Element;
  vPos, vNamePos: IntegerRAL;
  vOID: StringRAL;
  vValueDER: TBytes;
begin
  vPos := AExts.ContentStart;
  while vPos < AExts.Next do
  begin
    vExt := DerExpect(AData, vPos, ASN1_SEQUENCE, AExts.Next);
    vItem := DerChildren(AData, vExt);
    vOID := DerAsOID(AData, vItem);
    vItem := DerRead(AData, vItem.Next, vExt.Next);
    if vItem.Tag = ASN1_BOOLEAN then
      vItem := DerRead(AData, vItem.Next, vExt.Next);
    if vItem.Tag <> ASN1_OCTET_STRING then
      raise ERALX509.Create(ecX509Invalid);
    vValueDER := DerContent(AData, vItem);

    if vOID = OID_SUBJECT_ALT_NAME then
    begin
      vValue := DerRoot(vValueDER);
      vNamePos := vValue.ContentStart;
      while vNamePos < vValue.Next do
      begin
        vName := DerRead(vValueDER, vNamePos, vValue.Next);
        case vName.Tag of
          ASN1_CONTEXT or 2:
            FHostNames.Add(string(RALBytesToString(DerContent(vValueDER, vName))));
          ASN1_CONTEXT or 7:
            FHostNames.Add(string(RALFormatIPAddress(DerContent(vValueDER, vName))));
        end;
        vNamePos := vName.Next;
      end;
    end
    else if vOID = OID_BASIC_CONSTRAINTS then
    begin
      vValue := DerRoot(vValueDER);
      if vValue.ContentLength > 0 then
      begin
        vInner := DerChildren(vValueDER, vValue);
        FIsCA := (vInner.Tag = ASN1_BOOLEAN) and (vInner.ContentLength = 1) and
          (vValueDER[vInner.ContentStart] <> 0);
      end;
    end
    else if vOID = OID_SUBJECT_KEY_ID then
    begin
      vValue := DerRoot(vValueDER);
      FSubjectKeyId := DerContent(vValueDER, vValue);
    end
    else if vOID = OID_AUTHORITY_KEY_ID then
    begin
      vValue := DerRoot(vValueDER);
      if vValue.ContentLength > 0 then
      begin
        vInner := DerChildren(vValueDER, vValue);
        if vInner.Tag = ASN1_CONTEXT or 0 then
          FAuthorityKeyId := DerContent(vValueDER, vInner);
      end;
    end;
    vPos := vExt.Next;
  end;
end;

function TRALX509Certificate.GetHostNames: TStrings;
begin
  Result := FHostNames;
end;

function TRALX509Certificate.ToPEM: StringRAL;
begin
  Result := PemEncode('CERTIFICATE', FDER);
end;

function TRALX509Certificate.IsSelfIssued: boolean;
begin
  Result := RALSameBytes(FIssuerDER, FSubjectDER);
end;

function TRALX509Certificate.IsSelfSigned: boolean;
var
  vKey: TRALRSAKey;
begin
  Result := IsSelfIssued;
  if not Result then
    Exit;

  vKey := PublicKey;
  if vKey <> nil then
  begin
    try
      Result := VerifySignature(vKey);
    finally
      vKey.Free;
    end;
  end
  else if RALX509SignatureKnown(FSignatureOID) then
    Result := VerifySignatureBy(FPublicKeyInfo)
  else
  begin
    { not RSA: nothing here checks the signature, so the key identifiers
      decide - a certificate issued by another key of the same name carries
      that key's id in its authority key identifier }
    Result := (Length(FAuthorityKeyId) = 0) or
      RALSameBytes(FAuthorityKeyId, FSubjectKeyId);
  end;
end;

var
  GSigOIDs: TStringList = nil;
  GSigChecks: array of TRALX509SignatureCheck;
  GSigLock: TCriticalSection = nil;

procedure RALRegisterX509Signature(const AOID: StringRAL; ACheck: TRALX509SignatureCheck);
var
  vIdx: IntegerRAL;
begin
  GSigLock.Enter;
  try
    vIdx := GSigOIDs.IndexOf(string(AOID));
    if vIdx < 0 then
    begin
      vIdx := GSigOIDs.Add(string(AOID));
      SetLength(GSigChecks, GSigOIDs.Count);
    end;
    GSigChecks[vIdx] := ACheck;
  finally
    GSigLock.Leave;
  end;
end;

procedure RALUnregisterX509Signature(const AOID: StringRAL);
var
  vIdx, vInt: IntegerRAL;
begin
  GSigLock.Enter;
  try
    vIdx := GSigOIDs.IndexOf(string(AOID));
    if vIdx < 0 then
      Exit;
    for vInt := vIdx to High(GSigChecks) - 1 do
      GSigChecks[vInt] := GSigChecks[vInt + 1];
    SetLength(GSigChecks, Length(GSigChecks) - 1);
    GSigOIDs.Delete(vIdx);
  finally
    GSigLock.Leave;
  end;
end;

function FindSignatureCheck(const AOID: StringRAL): TRALX509SignatureCheck;
var
  vIdx: IntegerRAL;
begin
  Result := nil;
  GSigLock.Enter;
  try
    vIdx := GSigOIDs.IndexOf(string(AOID));
    if vIdx >= 0 then
      Result := GSigChecks[vIdx];
  finally
    GSigLock.Leave;
  end;
end;

function RALX509SignatureKnown(const AOID: StringRAL): boolean;
begin
  Result := Assigned(FindSignatureCheck(AOID));
end;

function RALX509VerifyRegistered(const AOID: StringRAL; const ASubjectPublicKeyInfo,
  AData, ASignature: TBytes): boolean;
var
  vCheck: TRALX509SignatureCheck;
begin
  Result := False;
  vCheck := FindSignatureCheck(AOID);
  if not Assigned(vCheck) then
    Exit;
  try
    Result := vCheck(ASubjectPublicKeyInfo, AData, ASignature);
  except
    Result := False;
  end;
end;

function TRALX509Certificate.VerifySignatureBy(const AIssuerPublicKeyInfo: TBytes): boolean;
var
  vCheck: TRALX509SignatureCheck;
  vKey: TRALRSAKey;
begin
  Result := False;
  vCheck := FindSignatureCheck(FSignatureOID);
  if Assigned(vCheck) then
  begin
    try
      Result := vCheck(AIssuerPublicKeyInfo, FTBS, FSignature);
    except
      Result := False;
    end;
    Exit;
  end;
  try
    vKey := TRALRSAKey.FromPublicKeyInfo(AIssuerPublicKeyInfo);
  except
    Exit;
  end;
  try
    Result := VerifySignature(vKey);
  finally
    vKey.Free;
  end;
end;

function TRALX509Certificate.VerifySignature(AIssuerKey: TRALRSAKey): boolean;
var
  vInfo: TBytes;
begin
  Result := (AIssuerKey <> nil) and
    RALDigestInfoFor(FSignatureOID, FTBS, vInfo) and
    AIssuerKey.VerifyDigestInfo(vInfo, FSignature);
end;

function TRALX509Certificate.PublicKey: TRALRSAKey;
begin
  if FPublicKeyOID = OID_RSA_ENCRYPTION then
    Result := TRALRSAKey.FromPublicKeyInfo(FPublicKeyInfo)
  else
    Result := nil;
end;

function TRALX509Certificate.MatchesKey(AKey: TRALRSAKey): boolean;
var
  vPub: TRALRSAKey;
begin
  Result := False;
  vPub := PublicKey;
  if vPub = nil then
    Exit;
  try
    Result := vPub.SamePublicKey(AKey);
  finally
    vPub.Free;
  end;
end;

function TRALX509Certificate.IsValidAt(AWhenUTC: TDateTime): boolean;
begin
  Result := (AWhenUTC >= FNotBefore) and (AWhenUTC <= FNotAfter);
end;

function TRALX509Certificate.FingerprintSHA256: StringRAL;
begin
  Result := RALBytesToHex(RALSHA256Bytes(FDER));
end;

function TRALX509Certificate.FingerprintSHA1: StringRAL;
begin
  Result := RALBytesToHex(RALSHA1Bytes(FDER));
end;

{ builder }

/// A distinguished name with only ACommonName.
function BuildName(const ACommonName: StringRAL): TBytes;
begin
  Result := DerSequence([
    DerSet([DerSequence([DerOID(OID_COMMON_NAME), DerUTF8String(ACommonName)])])]);
end;

/// One Extension: the OID, the critical flag when set, and AValue.
function BuildExtension(const AOID: StringRAL; ACritical: boolean;
  const AValue: TBytes): TBytes;
begin
  if ACritical then
    Result := DerSequence([DerOID(AOID), DerBoolean(True), DerOctetString(AValue)])
  else
    Result := DerSequence([DerOID(AOID), DerOctetString(AValue)]);
end;

{ The subjectAltName value: DNS names, and IP addresses for the entries that parse as
  one. }
function BuildAltNames(AHostNames: TStrings): TBytes;
var
  vInt: IntegerRAL;
  vName, vUpper: StringRAL;
  vAddress: TBytes;
  vNames: array of TBytes;
begin
  SetLength(vNames, 0);
  if AHostNames <> nil then
    for vInt := 0 to AHostNames.Count - 1 do
    begin
      vName := RALTrim(StringRAL(AHostNames[vInt]));
      if vName = '' then
        Continue;
      vUpper := StringRAL(UpperCase(string(Copy(vName, 1, 4))));
      SetLength(vNames, Length(vNames) + 1);
      if Copy(vUpper, 1, 3) = 'IP:' then
      begin
        if not RALParseIPAddress(RALTrim(Copy(vName, 4, Length(vName))), vAddress) then
          raise ERALX509.CreateFmt(ecX509InvalidAddress, [string(vName)]);
        vNames[High(vNames)] := DerImplicit(7, vAddress);
      end
      else if vUpper = 'DNS:' then
        vNames[High(vNames)] := DerImplicit(2, RALStringToBytes(RALTrim(Copy(vName, 5,
          Length(vName)))))
      else if RALParseIPAddress(vName, vAddress) then
        vNames[High(vNames)] := DerImplicit(7, vAddress)
      else
        vNames[High(vNames)] := DerImplicit(2, RALStringToBytes(vName));
    end;
  Result := DerSequence(vNames);
end;

function RALBuildTBSCertificate(const ASubjectPublicKeyInfo: TBytes;
  const ACommonName: StringRAL; AHostNames: TStrings; ANotBeforeUTC,
  ANotAfterUTC: TDateTime; AIssuer: TRALX509Certificate;
  const ASignatureAlgorithm: TBytes; AIsCA: boolean; AKeyUsage: Cardinal): TBytes;
var
  vSerial, vSubject, vIssuerName, vSKI, vAKI, vExts, vKeyBits: TBytes;
  vKU: Cardinal;
  vExtList: array of TBytes;
  vRoot, vAlg, vBits: TRALASN1Element;
begin
  if ANotAfterUTC <= ANotBeforeUTC then
    raise ERALX509.Create(ecX509InvalidValidity);

  { the key identifier is taken from the subjectPublicKey bits }
  vRoot := DerRoot(ASubjectPublicKeyInfo);
  vAlg := DerExpect(ASubjectPublicKeyInfo, vRoot.ContentStart, ASN1_SEQUENCE, vRoot.Next);
  vBits := DerExpect(ASubjectPublicKeyInfo, vAlg.Next, ASN1_BIT_STRING, vRoot.Next);
  vKeyBits := DerAsBitString(ASubjectPublicKeyInfo, vBits);

  { 16 random bytes, positive, with the top byte never zero so the length is
    fixed (RFC 5280: at most 20 octets, and CAs are asked for 64 bits of
    randomness) }
  vSerial := RandomBytes(16);
  vSerial[0] := (vSerial[0] and $7F) or $01;

  vSubject := BuildName(ACommonName);
  { key identifier method 1 of RFC 5280: SHA-1 of the subjectPublicKey bits }
  vSKI := RALSHA1Bytes(vKeyBits);

  if AIssuer = nil then
  begin
    vIssuerName := vSubject;
    vAKI := vSKI;
  end
  else
  begin
    vIssuerName := Copy(AIssuer.FSubjectDER, 0, Length(AIssuer.FSubjectDER));
    vAKI := AIssuer.SubjectKeyId;
  end;

  SetLength(vExtList, 0);
  if AIsCA then
  begin
    vKU := RAL_KU_DIGITAL_SIGNATURE or RAL_KU_KEY_CERT_SIGN or RAL_KU_CRL_SIGN;
    SetLength(vExtList, 1);
    vExtList[0] := BuildExtension(OID_BASIC_CONSTRAINTS, True,
      DerSequence([DerBoolean(True)]));
  end
  else
  begin
    vKU := RAL_KU_DIGITAL_SIGNATURE or RAL_KU_KEY_ENCIPHERMENT;
    { a self-issued leaf is its own anchor when a client trusts it as a CA
      file, and OpenSSL 1.0.x only accepts a certificate as its own issuer when
      keyUsage allows keyCertSign (X509_check_issued) }
    if AIssuer = nil then
      vKU := vKU or RAL_KU_KEY_CERT_SIGN;
    SetLength(vExtList, 1);
    vExtList[0] := BuildExtension(OID_BASIC_CONSTRAINTS, True, DerSequence([]));
  end;
  if AKeyUsage <> 0 then
    vKU := AKeyUsage;

  SetLength(vExtList, Length(vExtList) + 1);
  vExtList[High(vExtList)] := BuildExtension(OID_KEY_USAGE, True, DerNamedBits(vKU));

  if not AIsCA then
  begin
    SetLength(vExtList, Length(vExtList) + 1);
    vExtList[High(vExtList)] := BuildExtension(OID_EXT_KEY_USAGE, False,
      DerSequence([DerOID(OID_SERVER_AUTH)]));
  end;

  if (AHostNames <> nil) and (AHostNames.Count > 0) then
  begin
    SetLength(vExtList, Length(vExtList) + 1);
    vExtList[High(vExtList)] := BuildExtension(OID_SUBJECT_ALT_NAME, False,
      BuildAltNames(AHostNames));
  end;

  SetLength(vExtList, Length(vExtList) + 1);
  vExtList[High(vExtList)] := BuildExtension(OID_SUBJECT_KEY_ID, False,
    DerOctetString(vSKI));
  if Length(vAKI) > 0 then
  begin
    SetLength(vExtList, Length(vExtList) + 1);
    vExtList[High(vExtList)] := BuildExtension(OID_AUTHORITY_KEY_ID, False,
      DerSequence([DerImplicit(0, vAKI)]));
  end;
  vExts := DerSequence(vExtList);

  Result := DerSequence([
    DerExplicit(0, DerIntegerValue(2)),
    DerIntegerBytes(vSerial),
    ASignatureAlgorithm,
    vIssuerName,
    DerSequence([DerTime(ANotBeforeUTC), DerTime(ANotAfterUTC)]),
    vSubject,
    ASubjectPublicKeyInfo,
    DerExplicit(3, vExts)]);
end;

function RALAssembleCertificate(const ATBS, ASignatureAlgorithm,
  ASignature: TBytes): TBytes;
begin
  Result := DerSequence([ATBS, ASignatureAlgorithm, DerBitString(ASignature)]);
end;

function RALCreateCertificate(ASubjectKey: TRALRSAKey; const ACommonName: StringRAL;
  AHostNames: TStrings; ANotBeforeUTC, ANotAfterUTC: TDateTime;
  AIssuer: TRALX509Certificate; AIssuerKey: TRALRSAKey; AIsCA: boolean): TBytes;
var
  vTBS, vSigAlg: TBytes;
  vSigner: TRALRSAKey;
begin
  if (ASubjectKey = nil) or ((AIssuer = nil) and not ASubjectKey.IsPrivate) then
    raise ERALX509.Create(ecX509NoKey);
  if (AIssuer <> nil) and ((AIssuerKey = nil) or not AIssuerKey.IsPrivate) then
    raise ERALX509.Create(ecX509NoKey);
  if (AIssuer <> nil) and not AIssuer.MatchesKey(AIssuerKey) then
    raise ERALX509.Create(ecX509IssuerKeyMismatch);

  if AIssuer = nil then
    vSigner := ASubjectKey
  else
    vSigner := AIssuerKey;

  vSigAlg := DerAlgorithm(OID_SHA256_WITH_RSA, DerNull);
  vTBS := RALBuildTBSCertificate(ASubjectKey.PublicKeyInfo, ACommonName, AHostNames,
    ANotBeforeUTC, ANotAfterUTC, AIssuer, vSigAlg, AIsCA, 0);
  Result := RALAssembleCertificate(vTBS, vSigAlg, vSigner.Sign(vTBS));
end;

{ AES-256-CBC, encryption only, on RALAESCore (AES-NI or the constant-time
  Pascal AES) }

function RALAES256CBCEncrypt(const AKey, AIV, AData: TBytes): TBytes;
var
  vKey: TRALAESKey;
  vChain: array[0..15] of Byte;
  vPad, vInt: IntegerRAL;
begin
  Result := nil;
  if Length(AIV) <> 16 then
    raise ERALX509.Create(ecX509AESKey);
  if (Length(AKey) <> 32) or not RALAESExpandKey(@AKey[0], 32, vKey) then
    raise ERALX509.Create(ecX509AESKey);

  vPad := 16 - Length(AData) mod 16;
  SetLength(Result, Length(AData) + vPad);
  if Length(AData) > 0 then
    Move(AData[0], Result[0], Length(AData));
  for vInt := Length(AData) to High(Result) do
    Result[vInt] := vPad;

  Move(AIV[0], vChain[0], 16);
  RALAESEncryptCBC(vKey, @vChain[0], @Result[0], @Result[0], Length(Result) div 16);
  RALAESWipe(vKey);
end;

{ key derivation }

/// HMAC-SHA256 of AData with a binary AKey, on the hash object AHash.
function HMACSHA256(AHash: TRALSHA2_32; const AKey, AData: TBytes): TBytes;
begin
  AHash.HMACBegin(AKey);
  if Length(AData) > 0 then
    AHash.HMACUpdate(@AData[0], Length(AData));
  Result := AHash.HMACEnd;
end;

function RALPBKDF2SHA256(const APassword, ASalt: TBytes; AIterations,
  AKeyLength: IntegerRAL): TBytes;
var
  vHash: TRALSHA2_32;
  vBlock, vIter, vInt, vPos, vLen: IntegerRAL;
  vU, vT, vFirst: TBytes;
begin
  Result := nil;
  SetLength(Result, AKeyLength);
  vHash := TRALSHA2_32.Create;
  try
    vPos := 0;
    vBlock := 1;
    while vPos < AKeyLength do
    begin
      SetLength(vFirst, Length(ASalt) + 4);
      if Length(ASalt) > 0 then
        Move(ASalt[0], vFirst[0], Length(ASalt));
      vFirst[Length(ASalt)] := Byte(vBlock shr 24);
      vFirst[Length(ASalt) + 1] := Byte(vBlock shr 16);
      vFirst[Length(ASalt) + 2] := Byte(vBlock shr 8);
      vFirst[Length(ASalt) + 3] := Byte(vBlock);

      vU := HMACSHA256(vHash, APassword, vFirst);
      vT := Copy(vU, 0, Length(vU));
      for vIter := 2 to AIterations do
      begin
        vU := HMACSHA256(vHash, APassword, vU);
        for vInt := 0 to High(vT) do
          vT[vInt] := vT[vInt] xor vU[vInt];
      end;

      vLen := AKeyLength - vPos;
      if vLen > Length(vT) then
        vLen := Length(vT);
      Move(vT[0], Result[vPos], vLen);
      Inc(vPos, vLen);
      Inc(vBlock);
    end;
  finally
    vHash.Free;
  end;
end;

function RALPKCS12KDFSHA256(const APassword, ASalt: TBytes; AID: Byte;
  AIterations, AKeyLength: IntegerRAL): TBytes;
const
  cU = 32;
  cV = 64;
var
  vHash: TRALSHA2_32;
  vD, vS, vP, vI, vA, vB: TBytes;
  vInt, vIter, vPos, vLen, vJ, vK: IntegerRAL;
  vCarry: Cardinal;
begin
  Result := nil;
  vHash := TRALSHA2_32.Create;
  try
    SetLength(vD, cV);
    for vInt := 0 to cV - 1 do
      vD[vInt] := AID;

    { salt and password each repeated to a multiple of v }
    SetLength(vS, cV * ((Length(ASalt) + cV - 1) div cV));
    for vInt := 0 to High(vS) do
      vS[vInt] := ASalt[vInt mod Length(ASalt)];
    SetLength(vP, cV * ((Length(APassword) + cV - 1) div cV));
    for vInt := 0 to High(vP) do
      vP[vInt] := APassword[vInt mod Length(APassword)];
    vI := DerConcat([vS, vP]);

    SetLength(Result, AKeyLength);
    vPos := 0;
    while vPos < AKeyLength do
    begin
      vHash.HashBegin;
      vHash.HashUpdate(@vD[0], cV);
      if Length(vI) > 0 then
        vHash.HashUpdate(@vI[0], Length(vI));
      vA := vHash.HashEnd;
      for vIter := 2 to AIterations do
      begin
        vHash.HashBegin;
        vHash.HashUpdate(@vA[0], Length(vA));
        vA := vHash.HashEnd;
      end;

      vLen := AKeyLength - vPos;
      if vLen > cU then
        vLen := cU;
      Move(vA[0], Result[vPos], vLen);
      Inc(vPos, vLen);
      if vPos >= AKeyLength then
        Break;

      { I_j becomes (I_j + B + 1) mod 2^(8v), B being A repeated to v bytes }
      SetLength(vB, cV);
      for vInt := 0 to cV - 1 do
        vB[vInt] := vA[vInt mod cU];
      vJ := 0;
      while vJ < Length(vI) do
      begin
        vCarry := 1;
        for vK := cV - 1 downto 0 do
        begin
          vCarry := vCarry + vI[vJ + vK] + vB[vK];
          vI[vJ + vK] := Byte(vCarry);
          vCarry := vCarry shr 8;
        end;
        Inc(vJ, cV);
      end;
    end;
  finally
    vHash.Free;
  end;
end;

{ PKCS#12 }

{ The password as a big-endian BMPString with its two zero bytes at the end (RFC 7292
  B.1). }
function BMPPassword(const APassword: StringRAL): TBytes;
var
  vWide: UnicodeString;
  vInt: IntegerRAL;
begin
  Result := nil;
  vWide := UnicodeString(APassword);
  SetLength(Result, Length(vWide) * 2 + 2);
  for vInt := 1 to Length(vWide) do
  begin
    Result[(vInt - 1) * 2] := Byte(Ord(vWide[vInt]) shr 8);
    Result[(vInt - 1) * 2 + 1] := Byte(Ord(vWide[vInt]));
  end;
  Result[High(Result) - 1] := 0;
  Result[High(Result)] := 0;
end;

/// AlgorithmIdentifier of PBES2 and the ciphertext of AData under it.
procedure PBES2Encrypt(const APassword: StringRAL; AIterations: IntegerRAL;
  const AData: TBytes; out AAlgorithm, ACipher: TBytes);
var
  vSalt, vIV, vKey: TBytes;
begin
  vSalt := RandomBytes(16);
  vIV := RandomBytes(16);
  vKey := RALPBKDF2SHA256(RALStringToBytes(APassword), vSalt, AIterations, 32);
  ACipher := RALAES256CBCEncrypt(vKey, vIV, AData);
  AAlgorithm := DerAlgorithm(OID_PBES2, DerSequence([
    DerAlgorithm(OID_PBKDF2, DerSequence([
      DerOctetString(vSalt),
      DerIntegerValue(AIterations),
      DerAlgorithm(OID_HMAC_SHA256, DerNull)])),
    DerAlgorithm(OID_AES256_CBC, DerOctetString(vIV))]));
end;

function RALCreatePKCS12(const ACertDER: TBytes; AKey: TRALRSAKey;
  const APassword: StringRAL; const AFriendlyName: StringRAL;
  AIterations: IntegerRAL): TBytes;
var
  vAttrs, vCertBag, vKeyBag, vAlg, vCipher, vCertInfo, vKeyInfo, vAuthSafe,
  vMacSalt, vMacKey, vMac: TBytes;
  vHash: TRALSHA2_32;
  vCert: TRALX509Certificate;
begin
  if (AKey = nil) or not AKey.IsPrivate then
    raise ERALX509.Create(ecX509NoKey);
  vCert := TRALX509Certificate.Create(ACertDER);
  try
    if not vCert.MatchesKey(AKey) then
      raise ERALX509.Create(ecX509KeyMismatch);
  finally
    vCert.Free;
  end;
  if AIterations < 1 then
    AIterations := RALPKCS12DefaultIterations;

  { the same local key id in both bags ties the key to its certificate }
  if AFriendlyName <> '' then
    vAttrs := DerSet([
      DerSequence([DerOID(OID_PKCS9_FRIENDLY_NAME), DerSet([DerBMPString(AFriendlyName)])]),
      DerSequence([DerOID(OID_PKCS9_LOCAL_KEY_ID), DerSet([DerOctetString(RALSHA1Bytes(ACertDER))])])])
  else
    vAttrs := DerSet([
      DerSequence([DerOID(OID_PKCS9_LOCAL_KEY_ID), DerSet([DerOctetString(RALSHA1Bytes(ACertDER))])])]);

  { the certificate, in an encryptedData }
  vCertBag := DerSequence([DerSequence([
    DerOID(OID_PKCS12_CERT_BAG),
    DerExplicit(0, DerSequence([DerOID(OID_PKCS9_X509_CERT),
      DerExplicit(0, DerOctetString(ACertDER))])),
    vAttrs])]);
  PBES2Encrypt(APassword, AIterations, vCertBag, vAlg, vCipher);
  vCertInfo := DerSequence([DerOID(OID_PKCS7_ENCRYPTED_DATA),
    DerExplicit(0, DerSequence([DerIntegerValue(0),
      DerSequence([DerOID(OID_PKCS7_DATA), vAlg, DerImplicit(0, vCipher)])]))]);

  { the key, shrouded, in a plain data }
  PBES2Encrypt(APassword, AIterations, AKey.PrivateKeyPKCS8, vAlg, vCipher);
  vKeyBag := DerSequence([DerSequence([
    DerOID(OID_PKCS12_KEY_BAG_SHROUDED),
    DerExplicit(0, DerSequence([vAlg, DerOctetString(vCipher)])),
    vAttrs])]);
  vKeyInfo := DerSequence([DerOID(OID_PKCS7_DATA),
    DerExplicit(0, DerOctetString(vKeyBag))]);

  vAuthSafe := DerSequence([vCertInfo, vKeyInfo]);

  vMacSalt := RandomBytes(16);
  vMacKey := RALPKCS12KDFSHA256(BMPPassword(APassword), vMacSalt, 3, AIterations, 32);
  vHash := TRALSHA2_32.Create;
  try
    vMac := HMACSHA256(vHash, vMacKey, vAuthSafe);
  finally
    vHash.Free;
  end;

  Result := DerSequence([
    DerIntegerValue(3),
    DerSequence([DerOID(OID_PKCS7_DATA), DerExplicit(0, DerOctetString(vAuthSafe))]),
    DerSequence([
      DerSequence([DerAlgorithm(OID_SHA256, DerNull), DerOctetString(vMac)]),
      DerOctetString(vMacSalt),
      DerIntegerValue(AIterations)])]);
end;

initialization
  GSigLock := TCriticalSection.Create;
  GSigOIDs := TStringList.Create;

finalization
  GSigOIDs.Free;
  GSigLock.Free;

end.
