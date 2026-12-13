/// Post-quantum keys as files: SubjectPublicKeyInfo and PKCS#8 in DER and PEM for ML-KEM, ML-DSA and SLH-DSA.
unit RALPQCKeys;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{ The formats are those of RFC 9935 (ML-KEM), RFC 9881 (ML-DSA) and RFC 9909
  (SLH-DSA): the public key is the raw key in a SubjectPublicKeyInfo with no
  parameters, and the private key a PKCS#8 whose payload is the seed (ML-KEM and
  ML-DSA: a [0] OCTET STRING), the expanded key (an OCTET STRING) or both (a
  SEQUENCE); SLH-DSA carries the raw private key. Keys are written as seed only
  when a seed is known, the form the RFCs recommend. }

interface

uses
  SysUtils,
  RALExceptions, RALTypes, RALTools, RALASN1, RALMLKEM, RALMLDSA, RALSLHDSA;

type
  /// The three families.
  TRALPQCKind = (pqkMLKEM, pqkMLDSA, pqkSLHDSA);

  /// A post-quantum key (public or private) of one parameter set.
  TRALPQCKey = class
  private
    FKind: TRALPQCKind;
    FParam: IntegerRAL;
    FPublic: TBytes;
    FPrivate: TBytes;
    FSeed: TBytes;
    function GetIsPrivate: boolean;
    function GetOID: StringRAL;
    function GetName: StringRAL;
    procedure Expand;
  public
    /// Wipes the private material.
    destructor Destroy; override;
    /// A new random key pair. AParam is the ordinal of TRALMLKEMParam, TRALMLDSAParam or TRALSLHDSAParam.
    class function Generate(AKind: TRALPQCKind; AParam: IntegerRAL): TRALPQCKey;
    /// A key pair from its seed (ML-KEM: d||z, 64 bytes; ML-DSA: 32 bytes; SLH-DSA: three n-byte seeds).
    class function FromSeed(AKind: TRALPQCKind; AParam: IntegerRAL;
      const ASeed: TBytes): TRALPQCKey;
    /// A public key from its raw bytes.
    class function FromPublicBytes(AKind: TRALPQCKind; AParam: IntegerRAL;
      const APublic: TBytes): TRALPQCKey;
    /// A public key from a SubjectPublicKeyInfo; raises when the algorithm is not post-quantum.
    class function FromPublicKeyInfo(const ADER: TBytes): TRALPQCKey;
    /// A private key from a PKCS#8; raises when the algorithm is not post-quantum.
    class function FromPKCS8(const ADER: TBytes): TRALPQCKey;
    /// A key from PEM text: PUBLIC KEY or PRIVATE KEY.
    class function FromPEM(const APEM: StringRAL): TRALPQCKey;
    /// Whether AOID is the OID of a post-quantum algorithm of this unit, and which one.
    class function FindOID(const AOID: StringRAL; out AKind: TRALPQCKind;
      out AParam: IntegerRAL): boolean;
    /// The OID of an algorithm.
    class function OIDOf(AKind: TRALPQCKind; AParam: IntegerRAL): StringRAL;

    /// The SubjectPublicKeyInfo DER.
    function PublicKeyInfo: TBytes;
    /// The PKCS#8 DER (seed only when there is a seed).
    function PKCS8: TBytes;
    /// PUBLIC KEY PEM.
    function PublicPEM: StringRAL;
    /// PRIVATE KEY PEM.
    function PrivatePEM: StringRAL;
    /// A key with only the public half.
    function PublicOnly: TRALPQCKey;
    /// Whether both keys hold the same public key.
    function SamePublicKey(AOther: TRALPQCKey): boolean;

    /// Signs (ML-DSA or SLH-DSA, pure, hedged); AContext is up to 255 bytes.
    function Sign(const AMessage: TBytes; const AContext: TBytes = nil): TBytes;
    /// Verifies a signature of the pure interface.
    function Verify(const AMessage, ASignature: TBytes; const AContext: TBytes = nil): boolean;
    /// ML-KEM: a shared key and the ciphertext that carries it.
    procedure Encapsulate(out ASharedKey, ACipher: TBytes);
    /// ML-KEM: the shared key of a ciphertext.
    function Decapsulate(const ACipher: TBytes): TBytes;

    /// The family.
    property Kind: TRALPQCKind read FKind;
    /// The ordinal of the parameter set in its own enumeration.
    property Param: IntegerRAL read FParam;
    /// The raw public key.
    property PublicKey: TBytes read FPublic;
    /// The seed of a private key made from one, empty otherwise.
    property Seed: TBytes read FSeed;
    /// Whether it holds a private key.
    property IsPrivate: boolean read GetIsPrivate;
    /// The algorithm OID.
    property OID: StringRAL read GetOID;
    /// The standard name ("ML-DSA-65", "SLH-DSA-SHA2-128s"...).
    property Name: StringRAL read GetName;
  end;

const
  /// Number of parameter sets of each family.
  RALPQCParamCount: array[TRALPQCKind] of IntegerRAL = (3, 3, 12);

implementation

const
  OID_ARC_SIG = '2.16.840.1.101.3.4.3.';
  OID_ARC_KEM = '2.16.840.1.101.3.4.4.';
  { ML-DSA 17..19; SLH-DSA 20..31 }
  SLH_NAMES: array[0..11] of StringRAL = (
    'SHA2-128s', 'SHA2-128f', 'SHA2-192s', 'SHA2-192f', 'SHA2-256s', 'SHA2-256f',
    'SHAKE-128s', 'SHAKE-128f', 'SHAKE-192s', 'SHAKE-192f', 'SHAKE-256s', 'SHAKE-256f');
  MLKEM_NAMES: array[0..2] of StringRAL = ('512', '768', '1024');
  MLDSA_NAMES: array[0..2] of StringRAL = ('44', '65', '87');

procedure Wipe(var A: TBytes);
begin
  if Length(A) > 0 then
    FillChar(A[0], Length(A), 0);
end;

function SlhN(AParam: IntegerRAL): IntegerRAL;
begin
  Result := RALSLHDSAPublicKeySize(TRALSLHDSAParam(AParam)) div 2;
end;

class function TRALPQCKey.OIDOf(AKind: TRALPQCKind; AParam: IntegerRAL): StringRAL;
begin
  case AKind of
    pqkMLKEM:
      Result := OID_ARC_KEM + StringRAL(IntToStr(1 + AParam));
    pqkMLDSA:
      Result := OID_ARC_SIG + StringRAL(IntToStr(17 + AParam));
  else
    Result := OID_ARC_SIG + StringRAL(IntToStr(20 + AParam));
  end;
end;

class function TRALPQCKey.FindOID(const AOID: StringRAL; out AKind: TRALPQCKind;
  out AParam: IntegerRAL): boolean;
var
  vKind: TRALPQCKind;
  vInt: IntegerRAL;
begin
  Result := False;
  AKind := pqkMLKEM;
  AParam := 0;
  for vKind := Low(TRALPQCKind) to High(TRALPQCKind) do
    for vInt := 0 to RALPQCParamCount[vKind] - 1 do
      if OIDOf(vKind, vInt) = AOID then
      begin
        AKind := vKind;
        AParam := vInt;
        Result := True;
        Exit;
      end;
end;

destructor TRALPQCKey.Destroy;
begin
  Wipe(FPrivate);
  Wipe(FSeed);
  inherited;
end;

function TRALPQCKey.GetIsPrivate: boolean;
begin
  Result := (Length(FPrivate) > 0) or (Length(FSeed) > 0);
end;

function TRALPQCKey.GetOID: StringRAL;
begin
  Result := OIDOf(FKind, FParam);
end;

function TRALPQCKey.GetName: StringRAL;
begin
  case FKind of
    pqkMLKEM:
      Result := 'ML-KEM-' + MLKEM_NAMES[FParam];
    pqkMLDSA:
      Result := 'ML-DSA-' + MLDSA_NAMES[FParam];
  else
    Result := 'SLH-DSA-' + SLH_NAMES[FParam];
  end;
end;

procedure TRALPQCKey.Expand;
var
  vD, vZ, vS1, vS2, vS3, vPub, vPriv: TBytes;
  vN: IntegerRAL;
begin
  { builds the public and expanded keys from the seed }
  case FKind of
    pqkMLKEM:
      begin
        vD := Copy(FSeed, 0, 32);
        vZ := Copy(FSeed, 32, 32);
        RALMLKEMKeyGenInternal(TRALMLKEMParam(FParam), vD, vZ, vPub, vPriv);
      end;
    pqkMLDSA:
      RALMLDSAKeyGenInternal(TRALMLDSAParam(FParam), FSeed, vPub, vPriv);
  else
    vN := SlhN(FParam);
    vS1 := Copy(FSeed, 0, vN);
    vS2 := Copy(FSeed, vN, vN);
    vS3 := Copy(FSeed, 2 * vN, vN);
    RALSLHDSAKeyGenInternal(TRALSLHDSAParam(FParam), vS1, vS2, vS3, vPub, vPriv);
  end;
  FPublic := vPub;
  FPrivate := vPriv;
end;

function SeedSize(AKind: TRALPQCKind; AParam: IntegerRAL): IntegerRAL;
begin
  case AKind of
    pqkMLKEM:
      Result := 64;
    pqkMLDSA:
      Result := 32;
  else
    Result := 3 * SlhN(AParam);
  end;
end;

class function TRALPQCKey.Generate(AKind: TRALPQCKind; AParam: IntegerRAL): TRALPQCKey;
var
  vPub, vPriv, vSeed: TBytes;
begin
  if (AParam < 0) or (AParam >= RALPQCParamCount[AKind]) then
    raise ERALException.Create('Unknown post-quantum parameter set');
  case AKind of
    pqkMLKEM:
      RALMLKEMGenerateKeyPair(TRALMLKEMParam(AParam), vPub, vPriv, vSeed);
    pqkMLDSA:
      RALMLDSAGenerateKeyPair(TRALMLDSAParam(AParam), vPub, vPriv, vSeed);
  else
    RALSLHDSAGenerateKeyPair(TRALSLHDSAParam(AParam), vPub, vPriv, vSeed);
  end;
  Result := TRALPQCKey.Create;
  Result.FKind := AKind;
  Result.FParam := AParam;
  Result.FPublic := vPub;
  Result.FPrivate := vPriv;
  Result.FSeed := vSeed;
end;

class function TRALPQCKey.FromSeed(AKind: TRALPQCKind; AParam: IntegerRAL;
  const ASeed: TBytes): TRALPQCKey;
begin
  if (AParam < 0) or (AParam >= RALPQCParamCount[AKind]) or
     (Length(ASeed) <> SeedSize(AKind, AParam)) then
    raise ERALException.Create('Invalid post-quantum seed');
  Result := TRALPQCKey.Create;
  Result.FKind := AKind;
  Result.FParam := AParam;
  Result.FSeed := Copy(ASeed, 0, Length(ASeed));
  Result.Expand;
end;

class function TRALPQCKey.FromPublicBytes(AKind: TRALPQCKind; AParam: IntegerRAL;
  const APublic: TBytes): TRALPQCKey;
begin
  if (AParam < 0) or (AParam >= RALPQCParamCount[AKind]) then
    raise ERALException.Create('Unknown post-quantum parameter set');
  Result := TRALPQCKey.Create;
  Result.FKind := AKind;
  Result.FParam := AParam;
  Result.FPublic := Copy(APublic, 0, Length(APublic));
end;

class function TRALPQCKey.FromPublicKeyInfo(const ADER: TBytes): TRALPQCKey;
var
  vRoot, vAlg, vBits: TRALASN1Element;
  vKind: TRALPQCKind;
  vParam: IntegerRAL;
  vOID: StringRAL;
  vKey: TBytes;
  vSize: IntegerRAL;
begin
  vRoot := DerRoot(ADER);
  if vRoot.Tag <> ASN1_SEQUENCE then
    raise ERALException.Create('Invalid SubjectPublicKeyInfo');
  vAlg := DerExpect(ADER, vRoot.ContentStart, ASN1_SEQUENCE, vRoot.Next);
  vOID := DerAsOID(ADER, DerChildren(ADER, vAlg));
  if not FindOID(vOID, vKind, vParam) then
    raise ERALException.Create('Not a post-quantum public key');
  vBits := DerExpect(ADER, vAlg.Next, ASN1_BIT_STRING, vRoot.Next);
  vKey := DerAsBitString(ADER, vBits);
  case vKind of
    pqkMLKEM:
      vSize := RALMLKEMEncapsKeySize(TRALMLKEMParam(vParam));
    pqkMLDSA:
      vSize := RALMLDSAPublicKeySize(TRALMLDSAParam(vParam));
  else
    vSize := RALSLHDSAPublicKeySize(TRALSLHDSAParam(vParam));
  end;
  if Length(vKey) <> vSize then
    raise ERALException.Create('Invalid post-quantum public key size');
  Result := TRALPQCKey.Create;
  Result.FKind := vKind;
  Result.FParam := vParam;
  Result.FPublic := vKey;
end;

class function TRALPQCKey.FromPKCS8(const ADER: TBytes): TRALPQCKey;
var
  vRoot, vItem, vAlg, vInner, vSub: TRALASN1Element;
  vKind: TRALPQCKind;
  vParam: IntegerRAL;
  vOID: StringRAL;
  vPayload, vSeed, vExp: TBytes;
  vDkSize, vEkSize: IntegerRAL;
begin
  vRoot := DerRoot(ADER);
  if vRoot.Tag <> ASN1_SEQUENCE then
    raise ERALException.Create('Invalid PKCS#8');
  vItem := DerExpect(ADER, vRoot.ContentStart, ASN1_INTEGER, vRoot.Next);
  vAlg := DerExpect(ADER, vItem.Next, ASN1_SEQUENCE, vRoot.Next);
  vOID := DerAsOID(ADER, DerChildren(ADER, vAlg));
  if not FindOID(vOID, vKind, vParam) then
    raise ERALException.Create('Not a post-quantum private key');
  vItem := DerExpect(ADER, vAlg.Next, ASN1_OCTET_STRING, vRoot.Next);
  vPayload := DerContent(ADER, vItem);

  Result := TRALPQCKey.Create;
  try
    Result.FKind := vKind;
    Result.FParam := vParam;
    if vKind = pqkSLHDSA then
    begin
      { the payload is the raw private key }
      vExp := vPayload;
      if Length(vExp) <> RALSLHDSAPrivateKeySize(TRALSLHDSAParam(vParam)) then
        raise ERALException.Create('Invalid SLH-DSA private key size');
      Result.FPrivate := vExp;
      Result.FPublic := Copy(vExp, 2 * SlhN(vParam), 2 * SlhN(vParam));
      Exit;
    end;

    if vKind = pqkMLKEM then
      vDkSize := RALMLKEMDecapsKeySize(TRALMLKEMParam(vParam))
    else
      vDkSize := RALMLDSAPrivateKeySize(TRALMLDSAParam(vParam));
    vInner := DerRoot(vPayload);
    SetLength(vSeed, 0);
    SetLength(vExp, 0);
    if vInner.Tag = ASN1_CONTEXT then
      vSeed := DerContent(vPayload, vInner)
    else if vInner.Tag = ASN1_OCTET_STRING then
      vExp := DerContent(vPayload, vInner)
    else if vInner.Tag = ASN1_SEQUENCE then
    begin
      vSub := DerChildren(vPayload, vInner);
      if vSub.Tag <> ASN1_OCTET_STRING then
        raise ERALException.Create('Invalid post-quantum private key');
      vSeed := DerContent(vPayload, vSub);
      vSub := DerRead(vPayload, vSub.Next, vInner.Next);
      if vSub.Tag <> ASN1_OCTET_STRING then
        raise ERALException.Create('Invalid post-quantum private key');
      vExp := DerContent(vPayload, vSub);
    end
    else
      raise ERALException.Create('Invalid post-quantum private key');

    if Length(vSeed) > 0 then
    begin
      if Length(vSeed) <> SeedSize(vKind, vParam) then
        raise ERALException.Create('Invalid post-quantum seed size');
      Result.FSeed := vSeed;
      Result.Expand;
      if (Length(vExp) > 0) and not RALSameBytes(vExp, Result.FPrivate) then
        raise ERALException.Create('Seed and expanded key do not match');
    end
    else
    begin
      if Length(vExp) <> vDkSize then
        raise ERALException.Create('Invalid post-quantum private key size');
      Result.FPrivate := vExp;
      if vKind = pqkMLKEM then
      begin
        { dk = dkPKE || ek || H(ek) || z }
        vEkSize := RALMLKEMEncapsKeySize(TRALMLKEMParam(vParam));
        Result.FPublic := Copy(vExp, vDkSize - 64 - vEkSize, vEkSize);
      end;
      { ML-DSA: the public key is not in the expanded form }
    end;
  except
    Result.Free;
    raise;
  end;
end;

class function TRALPQCKey.FromPEM(const APEM: StringRAL): TRALPQCKey;
var
  vLabel: StringRAL;
  vDER: TBytes;
begin
  vDER := PemDecode(APEM, '', vLabel);
  if Length(vDER) = 0 then
    raise ERALException.Create('No PEM block');
  if vLabel = 'PUBLIC KEY' then
    Result := FromPublicKeyInfo(vDER)
  else if vLabel = 'PRIVATE KEY' then
    Result := FromPKCS8(vDER)
  else
    raise ERALException.Create('Unsupported PEM label');
end;

function TRALPQCKey.PublicKeyInfo: TBytes;
begin
  if Length(FPublic) = 0 then
    raise ERALException.Create('The public key is not known');
  Result := DerSequence([DerAlgorithm(GetOID, nil), DerBitString(FPublic)]);
end;

function TRALPQCKey.PKCS8: TBytes;
var
  vInner: TBytes;
begin
  if not GetIsPrivate then
    raise ERALException.Create('Not a private key');
  if FKind = pqkSLHDSA then
    vInner := FPrivate
  else if Length(FSeed) > 0 then
    vInner := DerImplicit(0, FSeed)
  else
    vInner := DerOctetString(FPrivate);
  Result := DerSequence([DerIntegerValue(0), DerAlgorithm(GetOID, nil),
    DerOctetString(vInner)]);
end;

function TRALPQCKey.PublicPEM: StringRAL;
begin
  Result := PemEncode('PUBLIC KEY', PublicKeyInfo);
end;

function TRALPQCKey.PrivatePEM: StringRAL;
begin
  Result := PemEncode('PRIVATE KEY', PKCS8);
end;

function TRALPQCKey.PublicOnly: TRALPQCKey;
begin
  Result := TRALPQCKey.Create;
  Result.FKind := FKind;
  Result.FParam := FParam;
  Result.FPublic := Copy(FPublic, 0, Length(FPublic));
end;

function TRALPQCKey.SamePublicKey(AOther: TRALPQCKey): boolean;
begin
  Result := (AOther <> nil) and (AOther.FKind = FKind) and (AOther.FParam = FParam) and
    (Length(FPublic) > 0) and RALSameBytes(FPublic, AOther.FPublic);
end;

function TRALPQCKey.Sign(const AMessage, AContext: TBytes): TBytes;
begin
  if Length(FPrivate) = 0 then
    raise ERALException.Create('Not a private key');
  case FKind of
    pqkMLDSA:
      Result := RALMLDSASign(TRALMLDSAParam(FParam), FPrivate, AMessage, AContext);
    pqkSLHDSA:
      Result := RALSLHDSASign(TRALSLHDSAParam(FParam), FPrivate, AMessage, AContext);
  else
    raise ERALException.Create('An ML-KEM key does not sign');
  end;
end;

function TRALPQCKey.Verify(const AMessage, ASignature, AContext: TBytes): boolean;
begin
  if Length(FPublic) = 0 then
    raise ERALException.Create('The public key is not known');
  case FKind of
    pqkMLDSA:
      Result := RALMLDSAVerify(TRALMLDSAParam(FParam), FPublic, AMessage, AContext,
        ASignature);
    pqkSLHDSA:
      Result := RALSLHDSAVerify(TRALSLHDSAParam(FParam), FPublic, AMessage, AContext,
        ASignature);
  else
    raise ERALException.Create('An ML-KEM key does not verify');
  end;
end;

procedure TRALPQCKey.Encapsulate(out ASharedKey, ACipher: TBytes);
begin
  if FKind <> pqkMLKEM then
    raise ERALException.Create('Not an ML-KEM key');
  RALMLKEMEncaps(TRALMLKEMParam(FParam), FPublic, ASharedKey, ACipher);
end;

function TRALPQCKey.Decapsulate(const ACipher: TBytes): TBytes;
begin
  if (FKind <> pqkMLKEM) or (Length(FPrivate) = 0) then
    raise ERALException.Create('Not an ML-KEM private key');
  Result := RALMLKEMDecaps(TRALMLKEMParam(FParam), FPrivate, ACipher);
end;

end.
