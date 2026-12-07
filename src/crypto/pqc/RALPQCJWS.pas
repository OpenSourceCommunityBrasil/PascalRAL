/// ML-DSA for JOSE (RFC 9964): the AKP keys and the ML-DSA-44/65/87 algorithms of JWS and JWT, with no library.
unit RALPQCJWS;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{ Linking this unit registers the provider that RALJWS asks for keys of type
  "AKP": a JWK of kty AKP (alg ML-DSA-65, pub, and priv as the seed) becomes a
  TRALJWSKey, a PEM (PUBLIC KEY, PRIVATE KEY) of an ML-DSA key loads through
  LoadPublicKeyPEM and LoadPrivateKeyPEM, and TRALJWT signs and verifies the
  algorithms tjaMLDSA44, tjaMLDSA65 and tjaMLDSA87. The signature is ML-DSA with
  an empty context over the JWS signing input. Nothing needs OpenSSL. }

interface

implementation

uses
  SysUtils,
  RALTypes, RALJWS, RALPQCKeys, RALMLDSA;

type
  { An ML-DSA key as the JOSE layer sees it. }
  TMLDSAJWSKey = class(TRALJWSAKPKey)
  private
    FKey: TRALPQCKey;
  public
    constructor Create(AKey: TRALPQCKey);
    destructor Destroy; override;
    function Algorithm: StringRAL; override;
    function PublicKey: TBytes; override;
    function Seed: TBytes; override;
    function IsPrivate: boolean; override;
    function Sign(const AInput: TBytes): TBytes; override;
    function Verify(const AInput, ASignature: TBytes): boolean; override;
  end;

  { The provider of the three ML-DSA sizes. }
  TMLDSAJWSProvider = class(TRALJWSAKPProvider)
  public
    function Handles(const AAlgorithm: StringRAL): boolean; override;
    function FromPublic(const AAlgorithm: StringRAL; const APublic: TBytes): TRALJWSAKPKey; override;
    function FromSeed(const AAlgorithm: StringRAL; const ASeed: TBytes): TRALJWSAKPKey; override;
    function FromSPKI(const ADER: TBytes): TRALJWSAKPKey; override;
    function FromPKCS8(const ADER: TBytes): TRALJWSAKPKey; override;
  end;

var
  GProvider: TMLDSAJWSProvider = nil;

const
  JOSE_NAMES: array[0..2] of StringRAL = ('ML-DSA-44', 'ML-DSA-65', 'ML-DSA-87');

function ParamOf(const AAlgorithm: StringRAL): IntegerRAL;
var
  vInt: IntegerRAL;
begin
  Result := -1;
  for vInt := 0 to 2 do
    if AAlgorithm = JOSE_NAMES[vInt] then
      Exit(vInt);
end;

{ TMLDSAJWSKey }

constructor TMLDSAJWSKey.Create(AKey: TRALPQCKey);
begin
  inherited Create;
  FKey := AKey;
end;

destructor TMLDSAJWSKey.Destroy;
begin
  FKey.Free;
  inherited;
end;

function TMLDSAJWSKey.Algorithm: StringRAL;
begin
  Result := JOSE_NAMES[FKey.Param];
end;

function TMLDSAJWSKey.PublicKey: TBytes;
begin
  Result := FKey.PublicKey;
end;

function TMLDSAJWSKey.Seed: TBytes;
begin
  Result := FKey.Seed;
end;

function TMLDSAJWSKey.IsPrivate: boolean;
begin
  Result := FKey.IsPrivate;
end;

function TMLDSAJWSKey.Sign(const AInput: TBytes): TBytes;
begin
  Result := FKey.Sign(AInput, nil);
end;

function TMLDSAJWSKey.Verify(const AInput, ASignature: TBytes): boolean;
begin
  Result := (Length(ASignature) = RALMLDSASignatureSize(TRALMLDSAParam(FKey.Param))) and
    FKey.Verify(AInput, ASignature, nil);
end;

{ TMLDSAJWSProvider }

function TMLDSAJWSProvider.Handles(const AAlgorithm: StringRAL): boolean;
begin
  Result := ParamOf(AAlgorithm) >= 0;
end;

function TMLDSAJWSProvider.FromPublic(const AAlgorithm: StringRAL;
  const APublic: TBytes): TRALJWSAKPKey;
var
  vParam: IntegerRAL;
begin
  Result := nil;
  vParam := ParamOf(AAlgorithm);
  if (vParam < 0) or
     (Length(APublic) <> RALMLDSAPublicKeySize(TRALMLDSAParam(vParam))) then
    Exit;
  Result := TMLDSAJWSKey.Create(TRALPQCKey.FromPublicBytes(pqkMLDSA, vParam, APublic));
end;

function TMLDSAJWSProvider.FromSeed(const AAlgorithm: StringRAL;
  const ASeed: TBytes): TRALJWSAKPKey;
var
  vParam: IntegerRAL;
begin
  Result := nil;
  vParam := ParamOf(AAlgorithm);
  if (vParam < 0) or (Length(ASeed) <> 32) then
    Exit;
  Result := TMLDSAJWSKey.Create(TRALPQCKey.FromSeed(pqkMLDSA, vParam, ASeed));
end;

function TMLDSAJWSProvider.FromSPKI(const ADER: TBytes): TRALJWSAKPKey;
var
  vKey: TRALPQCKey;
begin
  Result := nil;
  try
    vKey := TRALPQCKey.FromPublicKeyInfo(ADER);
  except
    Exit;
  end;
  if vKey.Kind = pqkMLDSA then
    Result := TMLDSAJWSKey.Create(vKey)
  else
    vKey.Free;
end;

function TMLDSAJWSProvider.FromPKCS8(const ADER: TBytes): TRALJWSAKPKey;
var
  vKey: TRALPQCKey;
begin
  Result := nil;
  try
    vKey := TRALPQCKey.FromPKCS8(ADER);
  except
    Exit;
  end;
  { a key with no public half (the expanded form alone) has no thumbprint }
  if (vKey.Kind = pqkMLDSA) and (Length(vKey.PublicKey) > 0) then
    Result := TMLDSAJWSKey.Create(vKey)
  else
    vKey.Free;
end;

initialization
  GProvider := TMLDSAJWSProvider.Create;
  RALRegisterJWSAKPProvider(GProvider);

finalization
  RALUnregisterJWSAKPProvider(GProvider);

end.
