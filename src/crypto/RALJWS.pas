{ Asymmetric keys of JSON Web Signature (RFC 7515/7518): RSA and ECDSA through
  OpenSSL, read from PEM or from a JWK (RFC 7517), and JWK sets. }
unit RALJWS;

{ Delphi mode matches the shared JSON and cryptography units. }
{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{ OpenSSL is loaded the first time a key is used, never at startup: an
  application that signs its tokens with HMAC does not need the library at all.
  RSA keys sign with PKCS#1 v1.5 (RS256/384/512) and EC keys with ECDSA on P-256
  or P-384 (ES256/ES384). A JWS carries the ECDSA signature as r and s side by
  side, while OpenSSL produces and expects the DER sequence of the two: the
  conversion happens here, both ways.

  A JWK holds the public numbers, not a key OpenSSL can read, so they are
  written into a SubjectPublicKeyInfo (the DER inside a "PUBLIC KEY" PEM) and
  read from there; the numbers of a PEM key come back the same way. That keeps
  to the functions both OpenSSL 1.1.1 and 3 export - the 3.x way of building a
  key from its parts does not exist in 1.1. }

interface

uses
  Classes, SysUtils,
  RALExceptions, RALErrorCodes, RALTypes, RALBase64, RALJson, RALHashBase,
  RALSHA2_32, RALOpenSSL, RALASN1, SyncObjs;

type
  /// The kind of a JWS key (jktAKP: a post-quantum key of a package such as RALPQCJWS).
  TRALJWSKeyType = (jktNone, jktRSA, jktEC, jktAKP);
  /// The hash of a JWS signature.
  TRALJWSDigest = (jdSHA256, jdSHA384, jdSHA512);

  { A key of the "AKP" (algorithm key pair) type of JOSE, the post-quantum one: a
    package that implements the algorithm creates these (RALPQCJWS: ML-DSA). }
  TRALJWSAKPKey = class
  public
    /// The JOSE algorithm name of the key ('ML-DSA-65').
    function Algorithm: StringRAL; virtual; abstract;
    /// The raw public key.
    function PublicKey: TBytes; virtual; abstract;
    /// The seed (the "priv" member), empty when the key has none.
    function Seed: TBytes; virtual; abstract;
    /// Whether the key can sign.
    function IsPrivate: boolean; virtual; abstract;
    /// The signature of AInput.
    function Sign(const AInput: TBytes): TBytes; virtual; abstract;
    /// Whether ASignature is the signature of AInput.
    function Verify(const AInput, ASignature: TBytes): boolean; virtual; abstract;
  end;

  /// Makes AKP keys; every method answers nil for what it does not handle.
  TRALJWSAKPProvider = class
  public
    /// Whether the algorithm name is one this provider handles.
    function Handles(const AAlgorithm: StringRAL): boolean; virtual; abstract;
    /// A public key from its raw bytes.
    function FromPublic(const AAlgorithm: StringRAL; const APublic: TBytes): TRALJWSAKPKey;
      virtual; abstract;
    /// A private key from its seed.
    function FromSeed(const AAlgorithm: StringRAL; const ASeed: TBytes): TRALJWSAKPKey;
      virtual; abstract;
    /// A public key from a SubjectPublicKeyInfo.
    function FromSPKI(const ADER: TBytes): TRALJWSAKPKey; virtual; abstract;
    /// A private key from a PKCS#8.
    function FromPKCS8(const ADER: TBytes): TRALJWSAKPKey; virtual; abstract;
  end;

  /// One key: private (signs and verifies) or public (verifies)
  TRALJWSKey = class
  private
    FCurve: StringRAL;
    /// RSA exponent.
    FE: TBytes;
    /// The post-quantum key, for jktAKP.
    FAKP: TRALJWSAKPKey;
    FKeyID: StringRAL;
    FKeyType: TRALJWSKeyType;
    /// RSA modulus.
    FN: TBytes;
    /// The OpenSSL key.
    FPKey: TRALOpenSSLKey;
    FPrivate: boolean;
    /// EC point, x coordinate.
    FX: TBytes;
    /// EC point, y coordinate.
    FY: TBytes;

    /// Frees the key and empties every field.
    procedure Clear;
    /// Bytes of a coordinate of the curve (32 or 48).
    function CurveSize: IntegerRAL;
    /// Reads type, curve and public numbers out of the OpenSSL key.
    procedure ReadPublicKey;
    /// Takes an OpenSSL key, freeing the one held.
    procedure SetPKey(APKey: TRALOpenSSLKey; APrivate: boolean);
    /// Takes an AKP key (nil is refused), freeing what was held.
    procedure SetAKP(AKey: TRALJWSAKPKey);
    /// The bytes of a text, as they are.
    class function InputBytes(const AInput: StringRAL): TBytes;
    /// Reads a PEM with the AKP providers; True when one took it.
    function LoadAKPPEM(const APEM: StringRAL; APrivate: boolean): boolean;
    function GetAlgorithm: StringRAL;
  public
    constructor Create;
    destructor Destroy; override;

    { The public JWK of this key, with KeyID as kid, "use":"sig" and AAlg as
      alg when given. }
    function AsJWK(const AAlg: StringRAL = ''): StringRAL;
    /// Whether OpenSSL 1.1.1 or later could be loaded
    class function Available: boolean;
    { Reads a public JWK (kty RSA or EC); kid becomes KeyID, the thumbprint
      when the JWK has none. }
    procedure LoadFromJWK(AJWK: TRALJSONObject); overload;
    /// Reads a public JWK from its JSON text.
    procedure LoadFromJWK(const AJSON: StringRAL); overload;
    /// A private key in PEM ("PRIVATE KEY", "RSA PRIVATE KEY", "EC PRIVATE KEY")
    procedure LoadPrivateKeyPEM(const APEM: StringRAL);
    /// A public key in PEM ("PUBLIC KEY")
    procedure LoadPublicKeyPEM(const APEM: StringRAL);
    /// The JWS signature of AInput: PKCS#1 v1.5 for RSA, r||s for EC
    function Sign(const AInput: StringRAL; ADigest: TRALJWSDigest): TBytes;
    /// JWK thumbprint (RFC 7638), base64url of SHA-256: a stable kid
    function Thumbprint: StringRAL;
    /// Whether ASignature is the JWS signature of AInput by this key.
    function Verify(const AInput: StringRAL; const ASignature: TBytes;
      ADigest: TRALJWSDigest): boolean;

    /// The JOSE algorithm of an AKP key ('ML-DSA-65'), empty for the others.
    property Algorithm: StringRAL read GetAlgorithm;
    /// 'P-256' or 'P-384' for an EC key
    property Curve: StringRAL read FCurve;
    /// Whether the key can sign.
    property IsPrivate: boolean read FPrivate;
    /// The kid of the key.
    property KeyID: StringRAL read FKeyID write FKeyID;
    /// RSA, EC, AKP (post-quantum), or none when nothing is loaded.
    property KeyType: TRALJWSKeyType read FKeyType;
  end;

  /// The keys of a JWK set document ({"keys":[...]}), as published at a jwks_uri
  TRALJWKSet = class
  private
    /// The keys, owned.
    FKeys: TList;

    function GetCount: IntegerRAL;
    function GetKey(AIndex: IntegerRAL): TRALJWSKey;
  public
    constructor Create;
    destructor Destroy; override;

    /// Frees every key.
    procedure Clear;
    /// The key with this kid; with AKeyID empty, the only key of the set
    function Find(const AKeyID: StringRAL): TRALJWSKey;
    /// Reads the set; a key of an unsupported type is skipped, not an error
    procedure LoadFromJSON(const AJSON: StringRAL);

    /// Number of keys.
    property Count: IntegerRAL read GetCount;
    /// The key at AIndex.
    property Keys[AIndex: IntegerRAL]: TRALJWSKey read GetKey;
  end;

/// Registers an AKP provider (owned: freed by RALUnregisterJWSAKPProvider or at exit).
procedure RALRegisterJWSAKPProvider(AProvider: TRALJWSAKPProvider);
/// Removes and frees a provider.
procedure RALUnregisterJWSAKPProvider(AProvider: TRALJWSAKPProvider);
/// Whether some registered provider handles the algorithm name.
function RALJWSAKPAvailable(const AAlgorithm: StringRAL): boolean;

/// base64url without padding, of bytes
function RALBase64UrlEncode(const AValue: TBytes): StringRAL;
/// bytes of a base64url text, padded or not
function RALBase64UrlDecode(const AValue: StringRAL): TBytes;

implementation

const
  /// DER of the rsaEncryption OID.
  cOidRSA: array[0..8] of Byte = ($2A, $86, $48, $86, $F7, $0D, $01, $01, $01);
  /// DER of the id-ecPublicKey OID.
  cOidEC: array[0..6] of Byte = ($2A, $86, $48, $CE, $3D, $02, $01);
  /// DER of the P-256 curve OID.
  cOidP256: array[0..7] of Byte = ($2A, $86, $48, $CE, $3D, $03, $01, $07);
  /// DER of the P-384 curve OID.
  cOidP384: array[0..4] of Byte = ($2B, $81, $04, $00, $22);

  /// DER tag of INTEGER.
  cTagInteger = $02;
  /// DER tag of BIT STRING.
  cTagBitString = $03;
  /// DER tag of NULL.
  cTagNull = $05;
  /// DER tag of OBJECT IDENTIFIER.
  cTagOID = $06;
  /// DER tag of SEQUENCE.
  cTagSequence = $30;

var
  GProviders: TList = nil;
  GProvidersLock: TCriticalSection = nil;

procedure RALRegisterJWSAKPProvider(AProvider: TRALJWSAKPProvider);
begin
  GProvidersLock.Enter;
  try
    if GProviders.IndexOf(AProvider) < 0 then
      GProviders.Add(AProvider);
  finally
    GProvidersLock.Leave;
  end;
end;

procedure RALUnregisterJWSAKPProvider(AProvider: TRALJWSAKPProvider);
begin
  GProvidersLock.Enter;
  try
    if GProviders.IndexOf(AProvider) >= 0 then
    begin
      GProviders.Remove(AProvider);
      AProvider.Free;
    end;
  finally
    GProvidersLock.Leave;
  end;
end;

/// The first key a provider makes: AMake is told each provider.
type
  TAKPMaker = function(AProvider: TRALJWSAKPProvider; const AText: StringRAL;
    const ABytes: TBytes): TRALJWSAKPKey;

function MakeFromPublic(AProvider: TRALJWSAKPProvider; const AText: StringRAL;
  const ABytes: TBytes): TRALJWSAKPKey;
begin
  Result := AProvider.FromPublic(AText, ABytes);
end;

function MakeFromSeed(AProvider: TRALJWSAKPProvider; const AText: StringRAL;
  const ABytes: TBytes): TRALJWSAKPKey;
begin
  Result := AProvider.FromSeed(AText, ABytes);
end;

function MakeFromSPKI(AProvider: TRALJWSAKPProvider; const AText: StringRAL;
  const ABytes: TBytes): TRALJWSAKPKey;
begin
  Result := AProvider.FromSPKI(ABytes);
end;

function MakeFromPKCS8(AProvider: TRALJWSAKPProvider; const AText: StringRAL;
  const ABytes: TBytes): TRALJWSAKPKey;
begin
  Result := AProvider.FromPKCS8(ABytes);
end;

function AskProviders(AMaker: TAKPMaker; const AText: StringRAL;
  const ABytes: TBytes): TRALJWSAKPKey;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  GProvidersLock.Enter;
  try
    for vInt := 0 to GProviders.Count - 1 do
    begin
      Result := AMaker(TRALJWSAKPProvider(GProviders[vInt]), AText, ABytes);
      if Result <> nil then
        Exit;
    end;
  finally
    GProvidersLock.Leave;
  end;
end;

function RALJWSAKPAvailable(const AAlgorithm: StringRAL): boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  GProvidersLock.Enter;
  try
    for vInt := 0 to GProviders.Count - 1 do
      if TRALJWSAKPProvider(GProviders[vInt]).Handles(AAlgorithm) then
        Exit(True);
  finally
    GProvidersLock.Leave;
  end;
end;

function RALBase64UrlEncode(const AValue: TBytes): StringRAL;
begin
  Result := TRALBase64.ToBase64Url(TRALBase64.Encode(AValue));
end;

function RALBase64UrlDecode(const AValue: StringRAL): TBytes;
begin
  Result := TRALBase64.DecodeAsBytes(TRALBase64.FromBase64Url(AValue));
end;

{ DER, only as much as a SubjectPublicKeyInfo and an ECDSA signature need }

/// The parts one after the other.
function Join(const AParts: array of TBytes): TBytes;
var
  vInt, vPos, vLen: IntegerRAL;
begin
  Result := nil;
  vLen := 0;
  for vInt := 0 to High(AParts) do
    vLen := vLen + Length(AParts[vInt]);
  SetLength(Result, vLen);
  vPos := 0;
  for vInt := 0 to High(AParts) do
    if Length(AParts[vInt]) > 0 then
    begin
      Move(AParts[vInt][0], Result[vPos], Length(AParts[vInt]));
      vPos := vPos + Length(AParts[vInt]);
    end;
end;

/// A TBytes of the open array.
function Bytes(const AValue: array of Byte): TBytes;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, Length(AValue));
  for vInt := 0 to High(AValue) do
    Result[vInt] := AValue[vInt];
end;

/// A DER element of ATag holding AContent.
function DERItem(ATag: Byte; const AContent: TBytes): TBytes;
var
  vLen: IntegerRAL;
  vHead: TBytes;
begin
  vLen := Length(AContent);
  if vLen < $80 then
    vHead := Bytes([ATag, vLen])
  else if vLen <= $FF then
    vHead := Bytes([ATag, $81, vLen])
  else if vLen <= $FFFF then
    vHead := Bytes([ATag, $82, vLen shr 8, vLen and $FF])
  else
    vHead := Bytes([ATag, $83, (vLen shr 16) and $FF, (vLen shr 8) and $FF,
      vLen and $FF]);
  Result := Join([vHead, AContent]);
end;

/// An unsigned big-endian number without its leading zeros.
function StripZeros(const AValue: TBytes): TBytes;
var
  vInt: IntegerRAL;
begin
  vInt := 0;
  while (vInt < High(AValue)) and (AValue[vInt] = 0) do
    Inc(vInt);
  Result := Copy(AValue, vInt, Length(AValue) - vInt);
end;

/// INTEGER is signed: a number whose first bit is set gets a zero in front.
function DERInteger(const AValue: TBytes): TBytes;
var
  vValue: TBytes;
begin
  vValue := StripZeros(AValue);
  if Length(vValue) = 0 then
    vValue := Bytes([0])
  else if (vValue[0] and $80) <> 0 then
    vValue := Join([Bytes([0]), vValue]);
  Result := DERItem(cTagInteger, vValue);
end;

/// Reads the element at APos and moves past it; False when it does not fit.
function DERRead(const AData: TBytes; var APos: IntegerRAL; out ATag: Byte;
  out AContent: TBytes): boolean;
var
  vLen, vCount: IntegerRAL;
begin
  Result := False;
  SetLength(AContent, 0);
  if APos + 2 > Length(AData) then
    Exit;
  ATag := AData[APos];
  vLen := AData[APos + 1];
  APos := APos + 2;
  if (vLen and $80) <> 0 then
  begin
    vCount := vLen and $7F;
    if (vCount = 0) or (vCount > 3) or (APos + vCount > Length(AData)) then
      Exit;
    vLen := 0;
    while vCount > 0 do
    begin
      vLen := (vLen shl 8) or AData[APos];
      Inc(APos);
      Dec(vCount);
    end;
  end;
  if APos + vLen > Length(AData) then
    Exit;
  AContent := Copy(AData, APos, vLen);
  APos := APos + vLen;
  Result := True;
end;

/// Whether A holds exactly B.
function SameBytes(const A: TBytes; const B: array of Byte): boolean;
var
  vInt: IntegerRAL;
begin
  Result := Length(A) = Length(B);
  if Result then
    for vInt := 0 to High(A) do
      if A[vInt] <> B[vInt] then
        Exit(False);
end;

{ left-padded with zeros to ASize bytes; longer is cut from the left, where
  only the zeros of a signed INTEGER can be }
function FixSize(const AValue: TBytes; ASize: IntegerRAL): TBytes;
var
  vValue: TBytes;
begin
  Result := nil;
  vValue := StripZeros(AValue);
  SetLength(Result, ASize);
  FillChar(Result[0], ASize, 0);
  if Length(vValue) > ASize then
    vValue := Copy(vValue, Length(vValue) - ASize, ASize);
  if Length(vValue) > 0 then
    Move(vValue[0], Result[ASize - Length(vValue)], Length(vValue));
end;

/// The DER SubjectPublicKeyInfo of an RSA modulus and exponent.
function SPKIForRSA(const AN, AE: TBytes): TBytes;
var
  vAlg, vKey: TBytes;
begin
  vAlg := DERItem(cTagSequence, Join([DERItem(cTagOID, Bytes(cOidRSA)),
    DERItem(cTagNull, nil)]));
  vKey := DERItem(cTagSequence, Join([DERInteger(AN), DERInteger(AE)]));
  Result := DERItem(cTagSequence, Join([vAlg,
    DERItem(cTagBitString, Join([Bytes([0]), vKey]))]));
end;

/// The DER SubjectPublicKeyInfo of an EC point on ACurve.
function SPKIForEC(const ACurve: StringRAL; const AX, AY: TBytes): TBytes;
var
  vCurve, vAlg: TBytes;
  vSize: IntegerRAL;
begin
  if ACurve = 'P-256' then
  begin
    vCurve := Bytes(cOidP256);
    vSize := 32;
  end
  else if ACurve = 'P-384' then
  begin
    vCurve := Bytes(cOidP384);
    vSize := 48;
  end
  else
    raise ERALException.Create(ecJWSUnsupportedKey);
  vAlg := DERItem(cTagSequence, Join([DERItem(cTagOID, Bytes(cOidEC)),
    DERItem(cTagOID, vCurve)]));
  Result := DERItem(cTagSequence, Join([vAlg, DERItem(cTagBitString,
    Join([Bytes([0, 4]), FixSize(AX, vSize), FixSize(AY, vSize)]))]));
end;

/// Maps the JWS hash to the encapsulated OpenSSL signature API.
function OpenSSLDigest(ADigest: TRALJWSDigest): TRALOpenSSLDigest;
begin
  case ADigest of
    jdSHA384: Result := osdSHA384;
    jdSHA512: Result := osdSHA512;
  else
    Result := osdSHA256;
  end;
end;

{ TRALJWSKey }

constructor TRALJWSKey.Create;
begin
  inherited Create;
  FPKey := nil;
  FAKP := nil;
  Clear;
end;

destructor TRALJWSKey.Destroy;
begin
  Clear;
  inherited Destroy;
end;

function TRALJWSKey.AsJWK(const AAlg: StringRAL): StringRAL;
var
  vJson: TRALJSONObject;
begin
  vJson := TRALJSONObject.Create;
  try
    case FKeyType of
      jktRSA:
      begin
        vJson.Add('kty', 'RSA');
        vJson.Add('n', RALBase64UrlEncode(StripZeros(FN)));
        vJson.Add('e', RALBase64UrlEncode(StripZeros(FE)));
      end;
      jktEC:
      begin
        vJson.Add('kty', 'EC');
        vJson.Add('crv', FCurve);
        vJson.Add('x', RALBase64UrlEncode(FixSize(FX, CurveSize)));
        vJson.Add('y', RALBase64UrlEncode(FixSize(FY, CurveSize)));
      end;
      jktAKP:
      begin
        vJson.Add('kty', 'AKP');
        vJson.Add('alg', FAKP.Algorithm);
        vJson.Add('pub', RALBase64UrlEncode(FAKP.PublicKey));
      end;
    else
      raise ERALException.Create(ecJWSInvalidKey);
    end;
    vJson.Add('use', 'sig');
    if FKeyID <> '' then
      vJson.Add('kid', FKeyID);
    if (AAlg <> '') and (FKeyType <> jktAKP) then
      vJson.Add('alg', AAlg);
    Result := vJson.ToJSON;
  finally
    vJson.Free;
  end;
end;

class function TRALJWSKey.Available: boolean;
begin
  Result := TRALOpenSSL.GetInstance.SupportsJWS;
end;

procedure TRALJWSKey.Clear;
begin
  FreeAndNil(FPKey);
  FreeAndNil(FAKP);
  FPrivate := False;
  FKeyType := jktNone;
  FCurve := '';
  SetLength(FN, 0);
  SetLength(FE, 0);
  SetLength(FX, 0);
  SetLength(FY, 0);
end;

function TRALJWSKey.CurveSize: IntegerRAL;
begin
  if FCurve = 'P-384' then
    Result := 48
  else
    Result := 32;
end;

procedure TRALJWSKey.LoadFromJWK(AJWK: TRALJSONObject);
var
  vType, vKid: StringRAL;
  vDER: TBytes;
  vKey: TRALOpenSSLKey;
  vAKP: TRALJWSAKPKey;

  function Member(const AName: StringRAL): StringRAL;
  var
    vValue: TRALJSONValue;
  begin
    Result := '';
    vValue := AJWK.Find(AName);
    if (vValue <> nil) and (not vValue.IsNull) then
      Result := vValue.AsString;
  end;

begin
  if AJWK = nil then
    raise ERALException.Create(ecJWSInvalidKey);

  vType := Member('kty');
  if vType = 'AKP' then
  begin
    { the public key, or the seed when the JWK carries "priv" }
    if Member('priv') <> '' then
      vAKP := AskProviders(MakeFromSeed, Member('alg'), RALBase64UrlDecode(Member('priv')))
    else
      vAKP := AskProviders(MakeFromPublic, Member('alg'), RALBase64UrlDecode(Member('pub')));
    if vAKP = nil then
      raise ERALException.Create(ecJWSUnsupportedKey);
    { a key and its "pub" must agree }
    if (Member('pub') <> '') and (Member('priv') <> '') and
       (RALBase64UrlEncode(vAKP.PublicKey) <> Member('pub')) then
    begin
      vAKP.Free;
      raise ERALException.Create(ecJWSInvalidKey);
    end;
    SetAKP(vAKP);
    vKid := Member('kid');
    if vKid = '' then
      vKid := Thumbprint;
    FKeyID := vKid;
    Exit;
  end;

  if not Available then
    raise ERALException.Create(ecJWSOpenSSL);
  if vType = 'RSA' then
    vDER := SPKIForRSA(RALBase64UrlDecode(Member('n')), RALBase64UrlDecode(Member('e')))
  else if vType = 'EC' then
    vDER := SPKIForEC(Member('crv'), RALBase64UrlDecode(Member('x')),
      RALBase64UrlDecode(Member('y')))
  else
    raise ERALException.Create(ecJWSUnsupportedKey);

  vKey := TRALOpenSSL.GetInstance.LoadPublicKeyDER(vDER);
  SetPKey(vKey, False);

  vKid := Member('kid');
  if vKid = '' then
    vKid := Thumbprint;
  FKeyID := vKid;
end;

procedure TRALJWSKey.LoadFromJWK(const AJSON: StringRAL);
var
  vJson: TRALJSONValue;
begin
  vJson := TRALJSON.ParseJSON(AJSON);
  try
    if not (vJson is TRALJSONObject) then
      raise ERALException.Create(ecJWSInvalidKey);
    LoadFromJWK(TRALJSONObject(vJson));
  finally
    vJson.Free;
  end;
end;

procedure TRALJWSKey.LoadPrivateKeyPEM(const APEM: StringRAL);
begin
  if LoadAKPPEM(APEM, True) then
    Exit;
  if not Available then
    raise ERALException.Create(ecJWSOpenSSL);
  SetPKey(TRALOpenSSL.GetInstance.LoadPrivateKeyPEM(APEM), True);
  if FKeyID = '' then
    FKeyID := Thumbprint;
end;

procedure TRALJWSKey.LoadPublicKeyPEM(const APEM: StringRAL);
begin
  if LoadAKPPEM(APEM, False) then
    Exit;
  if not Available then
    raise ERALException.Create(ecJWSOpenSSL);
  SetPKey(TRALOpenSSL.GetInstance.LoadPublicKeyPEM(APEM), False);
  if FKeyID = '' then
    FKeyID := Thumbprint;
end;

procedure TRALJWSKey.ReadPublicKey;
var
  vDER, vOuter, vAlg, vBits, vOid, vCurve, vKey, vPart: TBytes;
  vPos, vPos2, vSize: IntegerRAL;
  vTag: Byte;
begin
  vDER := FPKey.PublicKeyDER;

  vPos := 0;
  if not DERRead(vDER, vPos, vTag, vOuter) or (vTag <> cTagSequence) then
    raise ERALException.Create(ecJWSInvalidKey);
  vPos := 0;
  if not DERRead(vOuter, vPos, vTag, vAlg) or (vTag <> cTagSequence) or
     not DERRead(vOuter, vPos, vTag, vBits) or (vTag <> cTagBitString) or
     (Length(vBits) < 2) then
    raise ERALException.Create(ecJWSInvalidKey);
  vPos2 := 0;
  if not DERRead(vAlg, vPos2, vTag, vOid) or (vTag <> cTagOID) then
    raise ERALException.Create(ecJWSInvalidKey);

  { the first byte of a BIT STRING counts its unused bits: zero here }
  vKey := Copy(vBits, 1, Length(vBits) - 1);

  if SameBytes(vOid, cOidRSA) then
  begin
    FKeyType := jktRSA;
    vPos := 0;
    if not DERRead(vKey, vPos, vTag, vPart) or (vTag <> cTagSequence) then
      raise ERALException.Create(ecJWSInvalidKey);
    vKey := vPart;
    vPos := 0;
    if not DERRead(vKey, vPos, vTag, FN) or (vTag <> cTagInteger) or
       not DERRead(vKey, vPos, vTag, FE) or (vTag <> cTagInteger) then
      raise ERALException.Create(ecJWSInvalidKey);
    FN := StripZeros(FN);
    FE := StripZeros(FE);
  end
  else if SameBytes(vOid, cOidEC) then
  begin
    FKeyType := jktEC;
    if not DERRead(vAlg, vPos2, vTag, vCurve) or (vTag <> cTagOID) then
      raise ERALException.Create(ecJWSInvalidKey);
    if SameBytes(vCurve, cOidP256) then
      FCurve := 'P-256'
    else if SameBytes(vCurve, cOidP384) then
      FCurve := 'P-384'
    else
      raise ERALException.Create(ecJWSUnsupportedKey);
    vSize := CurveSize;
    { uncompressed point: 04 || x || y }
    if (Length(vKey) <> 1 + 2 * vSize) or (vKey[0] <> 4) then
      raise ERALException.Create(ecJWSUnsupportedKey);
    FX := Copy(vKey, 1, vSize);
    FY := Copy(vKey, 1 + vSize, vSize);
  end
  else
    raise ERALException.Create(ecJWSUnsupportedKey);
end;

procedure TRALJWSKey.SetAKP(AKey: TRALJWSAKPKey);
begin
  Clear;
  FAKP := AKey;
  FKeyType := jktAKP;
  FPrivate := AKey.IsPrivate;
end;

class function TRALJWSKey.InputBytes(const AInput: StringRAL): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(AInput));
  if Length(AInput) > 0 then
    Move(Pointer(AInput)^, Result[0], Length(AInput));
end;

function TRALJWSKey.GetAlgorithm: StringRAL;
begin
  if FAKP <> nil then
    Result := FAKP.Algorithm
  else
    Result := '';
end;

function TRALJWSKey.LoadAKPPEM(const APEM: StringRAL; APrivate: boolean): boolean;
var
  vDER: TBytes;
  vKey: TRALJWSAKPKey;
begin
  Result := False;
  GProvidersLock.Enter;
  try
    if GProviders.Count = 0 then
      Exit;
  finally
    GProvidersLock.Leave;
  end;
  vDER := PemDecode(APEM, '');
  if Length(vDER) = 0 then
    Exit;
  try
    if APrivate then
      vKey := AskProviders(MakeFromPKCS8, '', vDER)
    else
      vKey := AskProviders(MakeFromSPKI, '', vDER);
  except
    Exit;
  end;
  if vKey = nil then
    Exit;
  SetAKP(vKey);
  if FKeyID = '' then
    FKeyID := Thumbprint;
  Result := True;
end;

procedure TRALJWSKey.SetPKey(APKey: TRALOpenSSLKey; APrivate: boolean);
begin
  Clear;
  FPKey := APKey;
  FPrivate := APrivate;
  try
    ReadPublicKey;
  except
    Clear;
    raise;
  end;
end;

function TRALJWSKey.Sign(const AInput: StringRAL; ADigest: TRALJWSDigest): TBytes;
var
  vPos: IntegerRAL;
  vTag: Byte;
  vSeq, vR, vS: TBytes;
begin
  if FKeyType = jktAKP then
  begin
    if not FPrivate then
      raise ERALException.Create(ecJWSNoPrivateKey);
    Result := FAKP.Sign(InputBytes(AInput));
    Exit;
  end;
  if (FPKey = nil) or (not FPrivate) then
    raise ERALException.Create(ecJWSNoPrivateKey);

  Result := FPKey.Sign(AInput, OpenSSLDigest(ADigest));

  if FKeyType = jktEC then
  begin
    vPos := 0;
    if not DERRead(Result, vPos, vTag, vSeq) or (vTag <> cTagSequence) then
      raise ERALException.CreateFmt(ecOpenSSLCallFailed, ['EVP_DigestSign']);
    vPos := 0;
    if not DERRead(vSeq, vPos, vTag, vR) or not DERRead(vSeq, vPos, vTag, vS) then
      raise ERALException.CreateFmt(ecOpenSSLCallFailed, ['EVP_DigestSign']);
    Result := Join([FixSize(vR, CurveSize), FixSize(vS, CurveSize)]);
  end;
end;

function TRALJWSKey.Thumbprint: StringRAL;
var
  vText: StringRAL;
  vHash: TRALSHA2_32;
begin
  case FKeyType of
    jktRSA:
      vText := '{"e":"' + RALBase64UrlEncode(StripZeros(FE)) + '","kty":"RSA","n":"' +
        RALBase64UrlEncode(StripZeros(FN)) + '"}';
    jktAKP:
      vText := '{"alg":"' + FAKP.Algorithm + '","kty":"AKP","pub":"' +
        RALBase64UrlEncode(FAKP.PublicKey) + '"}';
    jktEC:
      vText := '{"crv":"' + FCurve + '","kty":"EC","x":"' +
        RALBase64UrlEncode(FixSize(FX, CurveSize)) + '","y":"' +
        RALBase64UrlEncode(FixSize(FY, CurveSize)) + '"}';
  else
    Exit('');
  end;
  vHash := TRALSHA2_32.Create;
  try
    vHash.Version := rsv256;
    vHash.OutputType := rhotBase64Url;
    Result := vHash.HashAsString(vText);
  finally
    vHash.Free;
  end;
end;

function TRALJWSKey.Verify(const AInput: StringRAL; const ASignature: TBytes;
  ADigest: TRALJWSDigest): boolean;
var
  vSig: TBytes;
  vSize: IntegerRAL;
begin
  Result := False;
  if FKeyType = jktAKP then
  begin
    Result := (Length(ASignature) > 0) and FAKP.Verify(InputBytes(AInput), ASignature);
    Exit;
  end;
  if (FPKey = nil) or (Length(ASignature) = 0) then
    Exit;

  vSig := ASignature;
  if FKeyType = jktEC then
  begin
    vSize := CurveSize;
    if Length(ASignature) <> 2 * vSize then
      Exit;
    vSig := DERItem(cTagSequence, Join([DERInteger(Copy(ASignature, 0, vSize)),
      DERInteger(Copy(ASignature, vSize, vSize))]));
  end;

  Result := FPKey.Verify(AInput, vSig, OpenSSLDigest(ADigest));
end;

{ TRALJWKSet }

constructor TRALJWKSet.Create;
begin
  inherited Create;
  FKeys := TList.Create;
end;

destructor TRALJWKSet.Destroy;
begin
  Clear;
  FreeAndNil(FKeys);
  inherited Destroy;
end;

procedure TRALJWKSet.Clear;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to Pred(FKeys.Count) do
    TObject(FKeys.Items[vInt]).Free;
  FKeys.Clear;
end;

function TRALJWKSet.Find(const AKeyID: StringRAL): TRALJWSKey;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  if AKeyID = '' then
  begin
    if FKeys.Count = 1 then
      Result := TRALJWSKey(FKeys.Items[0]);
    Exit;
  end;
  for vInt := 0 to Pred(FKeys.Count) do
    if TRALJWSKey(FKeys.Items[vInt]).KeyID = AKeyID then
      Exit(TRALJWSKey(FKeys.Items[vInt]));
end;

function TRALJWKSet.GetCount: IntegerRAL;
begin
  Result := FKeys.Count;
end;

function TRALJWKSet.GetKey(AIndex: IntegerRAL): TRALJWSKey;
begin
  Result := TRALJWSKey(FKeys.Items[AIndex]);
end;

procedure TRALJWKSet.LoadFromJSON(const AJSON: StringRAL);
var
  vJson, vKeys, vItem: TRALJSONValue;
  vInt: IntegerRAL;
  vKey: TRALJWSKey;
begin
  Clear;
  vJson := TRALJSON.ParseJSON(AJSON);
  try
    if not (vJson is TRALJSONObject) then
      raise ERALException.Create(ecJWSInvalidKey);
    vKeys := TRALJSONObject(vJson).Get('keys');
    if not (vKeys is TRALJSONArray) then
      raise ERALException.Create(ecJWSInvalidKey);
    for vInt := 0 to Pred(TRALJSONArray(vKeys).Count) do
    begin
      vItem := TRALJSONArray(vKeys).Get(vInt);
      if not (vItem is TRALJSONObject) then
        Continue;
      vKey := TRALJWSKey.Create;
      try
        vKey.LoadFromJWK(TRALJSONObject(vItem));
        FKeys.Add(vKey);
      except
        { an encryption key, an unsupported curve: not ours to verify with }
        vKey.Free;
      end;
    end;
  finally
    vJson.Free;
  end;
end;

initialization
  GProvidersLock := TCriticalSection.Create;
  GProviders := TList.Create;

finalization
  while GProviders.Count > 0 do
  begin
    TObject(GProviders[GProviders.Count - 1]).Free;
    GProviders.Delete(GProviders.Count - 1);
  end;
  GProviders.Free;
  GProvidersLock.Free;

end.
