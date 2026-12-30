{ Token structures of the authenticators: Basic credentials, JWT and Digest,
  and the parser of the auth-params they travel in. }
unit RALToken;

interface

uses
  Classes, SysUtils, DateUtils,
  RALExceptions, RALErrorCodes, RALTypes, RALSHA2_32, RALSHA2_64, RALHashBase,
  RALBase64, RALMD5, RALJson, RALTools, RALJWS;

type
  { Digest hashes: MD5, SHA-256 and SHA-512-256 (tdaSHA2_512). Each also has
    a -sess variant, TRALDigestParams.SessAlgorithm. }
  TRALDigestAlgorithm = (tdaMD5, tdaSHA2_256, tdaSHA2_512);
  /// A set of Digest algorithms.
  TRALDigestAlgorithms = set of TRALDigestAlgorithm;
  { HS* are HMAC with SignSecretKey; RS* (RSA) and ES* (ECDSA) sign with the
    private key of TRALJWT.SignKey and verify with its public key; ML-DSA-*
    (RFC 9964, a key of type AKP) needs a provider such as RALPQCJWS linked. }
  TRALJWTAlgorithm = (tjaHSHA256, tjaHSHA384, tjaHSHA512, tjaRS256, tjaRS384,
    tjaRS512, tjaES256, tjaES384, tjaMLDSA44, tjaMLDSA65, tjaMLDSA87);

/// Whether the algorithm signs with a key pair (RS*, ES*, ML-DSA-*) and not with a secret (HS*).
function RALJWTAlgorithmIsAsymmetric(AAlgorithm: TRALJWTAlgorithm): boolean;

type

  {$M+}
  /// The user name and password of a Basic credential and their base64 form.
  TRALAuthBasic = class
  private
    FAuthString: StringRAL;
    FPassword: StringRAL;
    FUserName: StringRAL;
  protected
    procedure SetAuthString(const AValue: StringRAL);
  published
    /// The base64 of user:password; assigning it decodes both.
    property AuthString: StringRAL read FAuthString write SetAuthString;
    /// The password.
    property Password: StringRAL read FPassword write FPassword;
    /// The user name.
    property UserName: StringRAL read FUserName write FUserName;
  end;
  {$M-}

  /// Class for header definitions of JWT Token
  TRALJWTHeader = class(TPersistent)
  private
    FAlgorithm: TRALJWTAlgorithm;
    FAlgorithmKnown: boolean;
    FHeaderType: StringRAL;
    FKeyID: StringRAL;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetAsJSON: StringRAL;
    /// Back to the defaults: typ JWT, HS256, no kid.
    procedure Initialize;
    procedure SetAsJSON(const AValue: StringRAL);
  public
    constructor Create;

    /// Sets a random kid.
    procedure createKeyID;

    { False when the alg of a token read is none this class knows: such a
      token is never valid. }
    property AlgorithmKnown: boolean read FAlgorithmKnown;
    /// The header as JSON; assigning it reads alg, typ and kid.
    property AsJSON: StringRAL read GetAsJSON write SetAsJSON;
  published
    /// The signing algorithm (alg).
    property Algorithm: TRALJWTAlgorithm read FAlgorithm write FAlgorithm;
    /// The token type (typ).
    property HeaderType: StringRAL read FHeaderType;
    /// The key identifier (kid).
    property KeyID: StringRAL read FKeyID write FKeyID;
  end;

  /// Class for "body" or Param part definitions of JWT Token
  TRALJWTParams = class(TPersistent)
  private
    FAudience: StringRAL;
    /// Claims other than the registered ones, as name=JSON value.
    FCustomClaims: TStringList;
    FExpiration: TDateTime;
    FId: StringRAL;
    FIssuedAt: TDateTime;
    FIssuer: StringRAL;
    FNotBefore: TDateTime;
    FSubject: StringRAL;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetAsJSON: StringRAL;
    procedure SetAsJSON(const AValue: StringRAL);
  public
    constructor Create;
    destructor Destroy; override;

    /// Sets a custom claim; one already there with the same key is replaced
    procedure AddClaim(const AKey: StringRAL; const AValue: StringRAL);
    /// Removes every claim.
    procedure Clear;
    { Adds every custom claim to AList as name=value lines (the registered ones are
      fields). }
    procedure CopyClaimsTo(AList: TStrings);
    /// Sets a random jti.
    procedure createNewId;
    /// Removes a custom claim.
    procedure DelClaim(const AKey: StringRAL);
    /// The JSON value of a custom claim, or empty.
    function GetClaim(const AKey: StringRAL): StringRAL;
    { Whether the aud claim names AAudience - aud may be one string or a
      JSON array of them. }
    function HasAudience(const AAudience: StringRAL): boolean;

    /// The claims as JSON; assigning it reads them all.
    property AsJSON: StringRAL read GetAsJSON write SetAsJSON;
  published
    /// The aud claim.
    property Audience: StringRAL read FAudience write FAudience;
    /// The exp claim, in UTC; 0 when absent.
    property Expiration: TDateTime read FExpiration write FExpiration;
    /// The jti claim.
    property Id: StringRAL read FId write FId;
    /// The iat claim, in UTC; 0 when absent.
    property IssuedAt: TDateTime read FIssuedAt write FIssuedAt;
    /// The iss claim.
    property Issuer: StringRAL read FIssuer write FIssuer;
    /// The nbf claim, in UTC; 0 when absent.
    property NotBefore: TDateTime read FNotBefore write FNotBefore;
    /// The sub claim.
    property Subject: StringRAL read FSubject write FSubject;
  end;

  {$M+}
  /// Class for the JWT structure definition
  TRALJWT = class
  private
    FHeader: TRALJWTHeader;
    FLeeway: IntegerRAL;
    FPayload: TRALJWTParams;
    FSignature: StringRAL;
    { the header and the payload as the token carried them, joined by their
      dot - what the signature was computed over }
    FSigningInput: StringRAL;
    FSignKey: TRALJWSKey;
    FSignSecretKey: StringRAL;
    /// The token text, when one was assigned.
    FToken: StringRAL;

    procedure SetHeader(const AValue: TRALJWTHeader);
    procedure SetPayload(const AValue: TRALJWTParams);
  protected
    /// The signed token of AHeader and APayload; ASignature receives its signature.
    function CreateToken(AHeader, APayload: StringRAL;
      var ASignature: StringRAL): StringRAL;
    function GetToken: StringRAL;
    procedure SetToken(AValue: StringRAL);
    /// The base64url signature of AInput with the header's algorithm
    function SignInput(const AInput: StringRAL): StringRAL;
  public
    constructor Create;
    destructor Destroy; override;

    /// The alg name of AAlgorithm ('HS256', 'RS256', 'ES256'...)
    class function AlgorithmName(AAlgorithm: TRALJWTAlgorithm): StringRAL;
    /// Whether the signature of the token read is good, dates aside
    function IsValidSignature: boolean;
    { Checks the token: the algorithm is the one this instance is set to (a
      token cannot choose it), the signature is over the token's own bytes,
      and exp/nbf hold, give or take Leeway. }
    function IsValidToken(const AValue: StringRAL = ''): boolean;
  published
    { both copy what they are given (RALAssignOwned): the objects are the
      token's own, and freed with it }
    property Header: TRALJWTHeader read FHeader write SetHeader;
    /// Seconds of clock difference tolerated on exp and nbf
    property Leeway: IntegerRAL read FLeeway write FLeeway;
    /// The claims; assigning copies them.
    property Payload: TRALJWTParams read FPayload write SetPayload;
    /// The signature segment of the token.
    property Signature: StringRAL read FSignature;
    { The key of RS*/ES* tokens: private to sign, public (or private) to
      verify. Not owned. }
    property SignKey: TRALJWSKey read FSignKey write FSignKey;
    /// The secret of the HMAC algorithms.
    property SignSecretKey: StringRAL read FSignSecretKey write FSignSecretKey;
    /// The signed token; assigning it reads header, claims and signature.
    property Token: StringRAL read GetToken write SetToken;
  end;
  {$M-}

  /// What a Digest challenge says (RFC 7616), and the client's counters
  TRALDigestParams = class(TPersistent)
  private
    FAlgorithm: TRALDigestAlgorithm;
    FCharset: StringRAL;
    FCNonce: StringRAL;
    FDomain: StringRAL;
    FNC: integer;
    FNonce: StringRAL;
    FOpaque: StringRAL;
    FQop: StringRAL;
    FRealm: StringRAL;
    FSessAlgorithm: boolean;
    FStale: boolean;
    FUserHash: boolean;
  protected
    procedure AssignTo(Dest: TPersistent); override;
  public
    /// Empties every parameter.
    procedure Clear;
  published
    /// The hash of the challenge.
    property Algorithm: TRALDigestAlgorithm read FAlgorithm write FAlgorithm;
    /// The charset parameter (UTF-8 or empty).
    property Charset: StringRAL read FCharset write FCharset;
    /// The client nonce.
    property CNonce: StringRAL read FCNonce write FCNonce;
    /// The URIs of the protection space.
    property Domain: StringRAL read FDomain write FDomain;
    /// Requests already sent with this nonce
    property NC: integer read FNC write FNC;
    /// The server nonce.
    property Nonce: StringRAL read FNonce write FNonce;
    /// The opaque value the client sends back as it came.
    property Opaque: StringRAL read FOpaque write FOpaque;
    { The one qop chosen from what the challenge offered: 'auth', or '' when
      the server offered none (RFC 2069). }
    property Qop: StringRAL read FQop write FQop;
    /// The realm.
    property Realm: StringRAL read FRealm write FRealm;
    /// Whether the algorithm is the -sess variant.
    property SessAlgorithm: boolean read FSessAlgorithm write FSessAlgorithm;
    { The challenge said stale=true: the credentials were right, the nonce
      had expired. }
    property Stale: boolean read FStale write FStale;
    /// Whether the user name travels hashed (RFC 7616 userhash).
    property UserHash: boolean read FUserHash write FUserHash;
  end;

  {$M+}
  /// Digest computations (RFC 7616, answers RFC 2617 and 2069 servers too)
  TRALDigest = class
  private
    FEntityBody: StringRAL;
    FMethod: StringRAL;
    FParams: TRALDigestParams;
    FPassword: StringRAL;
    FURL: StringRAL;
    FUserName: StringRAL;
  public
    constructor Create;
    destructor Destroy; override;

    /// 'MD5', 'SHA-256', 'SHA-512-256', with '-sess' when ASess
    class function AlgorithmName(AAlgorithm: TRALDigestAlgorithm;
      ASess: boolean = False): StringRAL;
    { The Authorization value ("Digest username=..., response=...") of the
      request in Method and URL, answering Params with Params.NC as nc and a
      new random cnonce. }
    function Authorization: StringRAL;
    /// Lowercase hex hash of AValue
    class function Hash(AAlgorithm: TRALDigestAlgorithm;
      const AValue: StringRAL): StringRAL;
    { H(A1) = H(user:realm:password) - what a server may keep instead of the
      password. }
    class function HashA1(AAlgorithm: TRALDigestAlgorithm; const AUser, ARealm,
      APassword: StringRAL): StringRAL;
    { Reads a Digest challenge - with or without the "Digest" in front; False
      when it is not a Digest challenge this class can answer. }
    function Load(const AChallenge: StringRAL): boolean;
    /// Reads an algorithm name; False for one not supported
    class function ParseAlgorithm(const AName: StringRAL;
      out AAlgorithm: TRALDigestAlgorithm; out ASess: boolean): boolean;
    { The response value. AHA1 is H(A1) of the plain algorithm; the -sess
      variant is derived here. AQop '' is the RFC 2069 form. }
    class function ResponseFor(AAlgorithm: TRALDigestAlgorithm; ASess: boolean;
      const AHA1, ANonce, ANC, ACNonce, AQop, AMethod, AURI: StringRAL): StringRAL;
    /// The username a userhash challenge wants: H(user:realm)
    class function UserHashOf(AAlgorithm: TRALDigestAlgorithm;
      const AUser, ARealm: StringRAL): StringRAL;
  published
    /// The body, for qop=auth-int (not offered yet by TRALServerDigest)
    property EntityBody: StringRAL read FEntityBody write FEntityBody;
    /// The HTTP method the response covers.
    property Method: StringRAL read FMethod write FMethod;
    /// The challenge and response parameters.
    property Params: TRALDigestParams read FParams write FParams;
    /// The password.
    property Password: StringRAL read FPassword write FPassword;
    /// The request-target: path and query, as it goes in the request line
    property URL: StringRAL read FURL write FURL;
    /// The user name.
    property UserName: StringRAL read FUserName write FUserName;
  end;
  {$M-}

{ Reads the auth-params of an Authorization or WWW-Authenticate value into
  AList as name=value, quoted-strings unquoted and unescaped (RFC 9110 11.2).
  Returns the scheme when the value starts with one ('Digest'), else '' }
function RALParseAuthParams(const AValue: StringRAL; AList: TStrings): StringRAL;
{ A WWW-Authenticate value may carry several challenges ("Basic realm=x,
  Digest realm=y, nonce=z"): one per line of AList, each starting with its
  scheme. }
procedure RALSplitChallenges(const AValue: StringRAL; AList: TStrings);
/// AValue as a quoted-string: in quotes, with '\' before '"' and '\'
function RALQuoteString(const AValue: StringRAL): StringRAL;

implementation

{ auth-params }

/// Whether AChar may appear in an HTTP token of an auth header.
function IsTokenChar(AChar: AnsiChar): boolean;
begin
  Result := not CharInSet(AChar, [#0..' ', '"', ',', '=', ';', #127]);
end;

type
  { one piece of an auth header: a bare token (a scheme, or a token68) or a
    name=value pair }
  TRALAuthPiece = record
    /// Where the piece starts in the header.
    First: IntegerRAL;
    /// The token, or the name of a pair.
    Name: StringRAL;
    /// The value of a pair, unquoted.
    Value: StringRAL;
    /// Whether the piece is name=value.
    IsPair: boolean;
  end;

/// The next piece from AIndex on; False at the end.
function NextPiece(const AValue: StringRAL; var AIndex: IntegerRAL;
  out APiece: TRALAuthPiece): boolean;
var
  vLast, vStart: IntegerRAL;
  { the bytes of a UTF8String, on every compiler - CharRAL is Char (UTF-16) on
    the Delphis before UTF8Char }
  vChar: AnsiChar;
begin
  Result := False;
  vLast := RALHighStr(AValue);
  while (AIndex <= vLast) and CharInSet(AValue[AIndex], [' ', #9, ',']) do
    Inc(AIndex);
  if AIndex > vLast then
    Exit;

  APiece.First := AIndex;
  APiece.Name := '';
  APiece.Value := '';
  APiece.IsPair := False;

  vStart := AIndex;
  while (AIndex <= vLast) and IsTokenChar(AValue[AIndex]) do
    Inc(AIndex);
  APiece.Name := Copy(AValue, vStart - POSINISTR + 1, AIndex - vStart);
  { a byte that starts no token nor '=' (a stray '"' or ';') is skipped as a
    piece with no name: the callers always move on }
  if (AIndex = vStart) and (AValue[AIndex] <> '=') then
  begin
    Inc(AIndex);
    Result := True;
    Exit;
  end;

  { a token68 (Basic's credentials) may end in '=' padding: '=' followed by
    another '=', a ',' or the end is padding, not a pair }
  vStart := AIndex;
  while (AIndex <= vLast) and CharInSet(AValue[AIndex], [' ', #9]) do
    Inc(AIndex);
  if (AIndex <= vLast) and (AValue[AIndex] = '=') and
     not ((AIndex < vLast) and (AValue[AIndex + 1] = '=')) and
     not ((AIndex = vLast) or CharInSet(AValue[AIndex + 1], [','])) then
  begin
    APiece.IsPair := True;
    Inc(AIndex);
    while (AIndex <= vLast) and CharInSet(AValue[AIndex], [' ', #9]) do
      Inc(AIndex);
    if (AIndex <= vLast) and (AValue[AIndex] = '"') then
    begin
      Inc(AIndex);
      while (AIndex <= vLast) and (AValue[AIndex] <> '"') do
      begin
        vChar := AValue[AIndex];
        if (vChar = '\') and (AIndex < vLast) then
        begin
          Inc(AIndex);
          vChar := AValue[AIndex];
        end;
        APiece.Value := APiece.Value + StringRAL(vChar);
        Inc(AIndex);
      end;
      Inc(AIndex); // the closing quote
    end
    else
    begin
      vStart := AIndex;
      while (AIndex <= vLast) and not CharInSet(AValue[AIndex], [',', ' ', #9]) do
        Inc(AIndex);
      APiece.Value := Copy(AValue, vStart - POSINISTR + 1, AIndex - vStart);
    end;
  end
  else
  begin
    AIndex := vStart;
    while (AIndex <= vLast) and (AValue[AIndex] = '=') do
    begin
      APiece.Name := APiece.Name + '=';
      Inc(AIndex);
    end;
  end;
  Result := True;
end;

function RALParseAuthParams(const AValue: StringRAL; AList: TStrings): StringRAL;
var
  vIndex: IntegerRAL;
  vPiece: TRALAuthPiece;
  vFirst: boolean;
begin
  Result := '';
  AList.Clear;
  vIndex := POSINISTR;
  vFirst := True;
  while NextPiece(AValue, vIndex, vPiece) do
  begin
    if (not vPiece.IsPair) and (vPiece.Name = '') then
      Continue; // a stray byte
    if vPiece.IsPair then
      AList.Add(LowerCase(string(vPiece.Name)) + '=' + string(vPiece.Value))
    else if vFirst then
      Result := vPiece.Name
    else
      Break; // the next challenge
    vFirst := False;
  end;
end;

procedure RALSplitChallenges(const AValue: StringRAL; AList: TStrings);
var
  vIndex, vStart: IntegerRAL;
  vPiece: TRALAuthPiece;

  procedure Flush(AUntil: IntegerRAL);
  var
    vText: StringRAL;
  begin
    if vStart < 0 then
      Exit;
    vText := StringRAL(Trim(string(Copy(AValue, vStart - POSINISTR + 1, AUntil - vStart))));
    while (vText <> '') and (vText[RALHighStr(vText)] = ',') do
      vText := StringRAL(Trim(string(Copy(vText, 1, Length(vText) - 1))));
    if vText <> '' then
      AList.Add(string(vText));
  end;

begin
  AList.Clear;
  vStart := -1;
  vIndex := POSINISTR;
  while NextPiece(AValue, vIndex, vPiece) do
  begin
    if (not vPiece.IsPair) and (vPiece.Name = '') then
      Continue; // a stray byte: never a scheme
    { a bare token right after a scheme is its token68, not a new scheme }
    if (not vPiece.IsPair) and ((vStart < 0) or (Pos(StringRAL('='), vPiece.Name) = 0)) then
    begin
      if (vStart >= 0) and (Pos(StringRAL(' '), StringRAL(Trim(string(Copy(AValue, vStart - POSINISTR + 1,
          vPiece.First - vStart))))) = 0) then
        Continue; // "Scheme token68": the token belongs to the scheme
      Flush(vPiece.First);
      vStart := vPiece.First;
    end;
  end;
  Flush(RALHighStr(AValue) + 1);
end;

function RALQuoteString(const AValue: StringRAL): StringRAL;
begin
  Result := StringRAL(StringReplace(string(AValue), '\', '\\', [rfReplaceAll]));
  Result := '"' + StringRAL(StringReplace(string(Result), '"', '\"', [rfReplaceAll])) + '"';
end;

{ TRALDigestParams }

procedure TRALDigestParams.AssignTo(Dest: TPersistent);
var
  vDest: TRALDigestParams;
begin
  if Dest is TRALDigestParams then
  begin
    vDest := TRALDigestParams(Dest);
    vDest.Algorithm := FAlgorithm;
    vDest.Charset := FCharset;
    vDest.CNonce := FCNonce;
    vDest.Domain := FDomain;
    vDest.NC := FNC;
    vDest.Nonce := FNonce;
    vDest.Opaque := FOpaque;
    vDest.Qop := FQop;
    vDest.Realm := FRealm;
    vDest.SessAlgorithm := FSessAlgorithm;
    vDest.Stale := FStale;
    vDest.UserHash := FUserHash;
  end
  else
    inherited AssignTo(Dest);
end;

procedure TRALDigestParams.Clear;
begin
  FAlgorithm := tdaMD5;
  FCharset := '';
  FCNonce := '';
  FDomain := '';
  FNC := 0;
  FNonce := '';
  FOpaque := '';
  FQop := '';
  FRealm := '';
  FSessAlgorithm := False;
  FStale := False;
  FUserHash := False;
end;

{ TRALDigest }

constructor TRALDigest.Create;
begin
  inherited;
  FParams := TRALDigestParams.Create;
end;

destructor TRALDigest.Destroy;
begin
  FreeAndNil(FParams);
  inherited Destroy;
end;

class function TRALDigest.AlgorithmName(AAlgorithm: TRALDigestAlgorithm;
  ASess: boolean): StringRAL;
begin
  case AAlgorithm of
    tdaSHA2_256: Result := 'SHA-256';
    tdaSHA2_512: Result := 'SHA-512-256';
  else
    Result := 'MD5';
  end;
  if ASess then
    Result := Result + '-sess';
end;

function TRALDigest.Authorization: StringRAL;
var
  vNC, vHA1, vUser: StringRAL;
begin
  vNC := StringRAL(LowerCase(IntToHex(FParams.NC, 8)));
  { a cnonce the server cannot predict: it is what makes the client's half of
    the response fresh }
  FParams.CNonce := RALBase64UrlEncode(RandomBytes(16));

  vHA1 := HashA1(FParams.Algorithm, FUserName, FParams.Realm, FPassword);
  vUser := FUserName;
  if FParams.UserHash then
    vUser := UserHashOf(FParams.Algorithm, FUserName, FParams.Realm);

  Result := 'Digest username=' + RALQuoteString(vUser) +
    ', realm=' + RALQuoteString(FParams.Realm) +
    ', nonce=' + RALQuoteString(FParams.Nonce) +
    ', uri=' + RALQuoteString(FURL) +
    ', algorithm=' + AlgorithmName(FParams.Algorithm, FParams.SessAlgorithm) +
    ', response=' + RALQuoteString(ResponseFor(FParams.Algorithm,
      FParams.SessAlgorithm, vHA1, FParams.Nonce, vNC, FParams.CNonce, FParams.Qop,
      FMethod, FURL));
  if FParams.Qop <> '' then
    Result := Result + ', qop=' + FParams.Qop + ', nc=' + vNC +
      ', cnonce=' + RALQuoteString(FParams.CNonce);
  if FParams.Opaque <> '' then
    Result := Result + ', opaque=' + RALQuoteString(FParams.Opaque);
  if FParams.UserHash then
    Result := Result + ', userhash=true';
end;

class function TRALDigest.Hash(AAlgorithm: TRALDigestAlgorithm;
  const AValue: StringRAL): StringRAL;
var
  vHash: TRALHashBase;
begin
  case AAlgorithm of
    tdaSHA2_256:
    begin
      vHash := TRALSHA2_32.Create;
      TRALSHA2_32(vHash).Version := rsv256;
    end;
    tdaSHA2_512:
    begin
      vHash := TRALSHA2_64.Create;
      TRALSHA2_64(vHash).Version := rsv512_256;
    end;
  else
    vHash := TRALMD5.Create;
  end;
  try
    vHash.OutputType := rhotHex;
    Result := StringRAL(LowerCase(string(vHash.HashAsString(AValue))));
  finally
    vHash.Free;
  end;
end;

class function TRALDigest.HashA1(AAlgorithm: TRALDigestAlgorithm; const AUser,
  ARealm, APassword: StringRAL): StringRAL;
begin
  Result := Hash(AAlgorithm, AUser + ':' + ARealm + ':' + APassword);
end;

function TRALDigest.Load(const AChallenge: StringRAL): boolean;
var
  vList: TStringList;
  vScheme, vQop, vItem: StringRAL;
  vAlgorithm: TRALDigestAlgorithm;
  vSess: boolean;
  vInt: IntegerRAL;
begin
  Result := False;
  vList := TStringList.Create;
  try
    vScheme := RALParseAuthParams(AChallenge, vList);
    if (vScheme <> '') and not SameText(string(vScheme), 'Digest') then
      Exit;

    vAlgorithm := tdaMD5;
    vSess := False;
    if (vList.Values['algorithm'] <> '') and
       not ParseAlgorithm(StringRAL(vList.Values['algorithm']), vAlgorithm, vSess) then
      Exit;
    if vList.Values['nonce'] = '' then
      Exit;

    FParams.Clear;
    FParams.Algorithm := vAlgorithm;
    FParams.SessAlgorithm := vSess;
    FParams.Realm := StringRAL(vList.Values['realm']);
    FParams.Nonce := StringRAL(vList.Values['nonce']);
    FParams.Opaque := StringRAL(vList.Values['opaque']);
    FParams.Domain := StringRAL(vList.Values['domain']);
    FParams.Charset := StringRAL(vList.Values['charset']);
    FParams.Stale := SameText(vList.Values['stale'], 'true');
    FParams.UserHash := SameText(vList.Values['userhash'], 'true');

    { qop is a list the server offers; the response names one. auth is the
      one this client does - auth-int needs the body as it goes on the wire }
    vQop := StringRAL(vList.Values['qop']);
    if vQop <> '' then
    begin
      vQop := StringRAL(StringReplace(string(vQop), ' ', '', [rfReplaceAll]) + ',');
      while vQop <> '' do
      begin
        vInt := Pos(StringRAL(','), vQop);
        vItem := StringRAL(LowerCase(string(Copy(vQop, 1, vInt - 1))));
        Delete(vQop, 1, vInt);
        if vItem = 'auth' then
          FParams.Qop := 'auth';
      end;
      if FParams.Qop = '' then
        Exit; // auth-int only
    end;
    Result := True;
  finally
    vList.Free;
  end;
end;

class function TRALDigest.ParseAlgorithm(const AName: StringRAL;
  out AAlgorithm: TRALDigestAlgorithm; out ASess: boolean): boolean;
var
  vName: StringRAL;
begin
  vName := StringRAL(UpperCase(Trim(string(AName))));
  ASess := Copy(vName, Length(vName) - 4, 5) = '-SESS';
  if ASess then
    vName := Copy(vName, 1, Length(vName) - 5);
  Result := True;
  if vName = 'MD5' then
    AAlgorithm := tdaMD5
  else if vName = 'SHA-256' then
    AAlgorithm := tdaSHA2_256
  else if vName = 'SHA-512-256' then
    AAlgorithm := tdaSHA2_512
  else
  begin
    AAlgorithm := tdaMD5;
    Result := False;
  end;
end;

class function TRALDigest.ResponseFor(AAlgorithm: TRALDigestAlgorithm;
  ASess: boolean; const AHA1, ANonce, ANC, ACNonce, AQop, AMethod,
  AURI: StringRAL): StringRAL;
var
  vHA1, vHA2: StringRAL;
begin
  vHA1 := AHA1;
  if ASess then
    vHA1 := Hash(AAlgorithm, vHA1 + ':' + ANonce + ':' + ACNonce);
  vHA2 := Hash(AAlgorithm, AMethod + ':' + AURI);
  if AQop <> '' then
    Result := Hash(AAlgorithm, vHA1 + ':' + ANonce + ':' + ANC + ':' + ACNonce + ':' +
      AQop + ':' + vHA2)
  else
    Result := Hash(AAlgorithm, vHA1 + ':' + ANonce + ':' + vHA2);
end;

class function TRALDigest.UserHashOf(AAlgorithm: TRALDigestAlgorithm;
  const AUser, ARealm: StringRAL): StringRAL;
begin
  Result := Hash(AAlgorithm, AUser + ':' + ARealm);
end;

{ TRALJWTHeader }

constructor TRALJWTHeader.Create;
begin
  Initialize;
end;

procedure TRALJWTHeader.createKeyID;
var
  vBytes: TBytes;
begin
  vBytes := randomBytes(8);
  FKeyID := TRALBase64.Encode(vBytes);
end;

function TRALJWTHeader.GetAsJSON: StringRAL;
var
  vJson: TRALJSONObject;
begin
  vJson := TRALJSONObject.Create;
  try
    vJson.Add('typ', FHeaderType);
    vJson.Add('alg', TRALJWT.AlgorithmName(FAlgorithm));

    if FKeyID <> '' then
      vJson.Add('kid', FKeyID);

    Result := vJson.ToJSON;
  finally
    FreeAndNil(vJson);
  end;
end;

procedure TRALJWTHeader.Initialize;
begin
  FHeaderType := 'JWT';
  FAlgorithm := tjaHSHA256;
  FAlgorithmKnown := True;
  FKeyID := '';
end;

procedure TRALJWTHeader.AssignTo(Dest: TPersistent);
begin
  if Dest is TRALJWTHeader then
  begin
    RALAssignProperties(Self, Dest);
    TRALJWTHeader(Dest).FHeaderType := FHeaderType; // read-only, not copied above
  end
  else
    inherited AssignTo(Dest);
end;

procedure TRALJWTHeader.SetAsJSON(const AValue: StringRAL);
var
  vParsed: TRALJSONValue;
  vJson: TRALJSONObject;
  vInt: IntegerRAL;
  vName: StringRAL;
  vValue: TRALJSONValue;
  vAux1: StringRAL;
  vAlg: TRALJWTAlgorithm;
begin
  vParsed := TRALJSON.ParseJSON(AValue);
  try
    { only an object is a header: anything else (reachable by any Bearer,
      before its signature is checked) leaves the header as it was, like text
      that does not parse at all }
    if vParsed is TRALJSONObject then
    begin
      vJson := TRALJSONObject(vParsed);
      Initialize;
      vInt := 0;
      while vInt < vJson.Count do
      begin
        vName := vJson.GetName(vInt);
        vValue := vJson.Get(vInt);
        if RALSameName(vName, 'typ') then
        begin
          FHeaderType := vValue.AsString;
        end
        else if RALSameName(vName, 'alg') then
        begin
          { an alg this class does not know ("none", say) is remembered as
            unknown, never read as HS256: IsValidToken refuses it }
          vAux1 := vValue.AsString;
          FAlgorithmKnown := False;
          for vAlg := Low(TRALJWTAlgorithm) to High(TRALJWTAlgorithm) do
            if vAux1 = TRALJWT.AlgorithmName(vAlg) then
            begin
              FAlgorithm := vAlg;
              FAlgorithmKnown := True;
            end;
        end
        else if RALSameName(vName, 'kid') then
        begin
          FKeyID := vValue.AsString;
        end;

        vInt := vInt + 1;
      end;
    end;
  finally
    FreeAndNil(vParsed);
  end;
end;

{ TRALJWTParams }

procedure TRALJWTParams.AddClaim(const AKey, AValue: StringRAL);
begin
  { a claim set twice is replaced, not duplicated: the list is sorted by the
    whole "key=value" line, and a key twice is invalid JSON. Renewing a token
    (OnRenewToken) sets claims again }
  DelClaim(AKey);
  FCustomClaims.Add(string(AKey + '=' + AValue));
end;

procedure TRALJWTParams.AssignTo(Dest: TPersistent);
begin
  if Dest is TRALJWTParams then
  begin
    RALAssignProperties(Self, Dest);
    { the claims of the application's own, which are not published:
      name=value lines, no objects }
    TRALJWTParams(Dest).FCustomClaims.Assign(FCustomClaims);
  end
  else
    inherited AssignTo(Dest);
end;

constructor TRALJWTParams.Create;
begin
  inherited Create;
  FCustomClaims := TStringList.Create;
  FCustomClaims.Sorted := True;
  Clear;
end;

procedure TRALJWTParams.createNewId;
var
  vBytes: TBytes;
begin
  vBytes := RandomBytes(10);
  FId := TRALBase64.Encode(vBytes);
end;

procedure TRALJWTParams.DelClaim(const AKey: StringRAL);
var
  vInt: IntegerRAL;
begin
  vInt := FCustomClaims.IndexOfName(string(AKey));
  if vInt >= 0 then
    FCustomClaims.Delete(vInt);
end;

destructor TRALJWTParams.Destroy;
begin
  FreeAndNil(FCustomClaims);
  inherited;
end;

function TRALJWTParams.GetAsJSON: StringRAL;
var
  vJson: TRALJSONObject;
  vInt: IntegerRAL;
begin
  vJson := TRALJSONObject.Create;
  try
    if FAudience <> '' then
      vJson.Add('aud', FAudience);

    { exp/iat/nbf are Unix time, which is UTC by definition; the fields hold
      local time (they come from Now). DateTimeToUnix treats its input as
      UTC, so the fields are converted first }
    if FExpiration > 0 then
      vJson.Add('exp', DateTimeToUnix(RALDateTimeToGMT(FExpiration)));

    if FIssuedAt > 0 then
      vJson.Add('iat', DateTimeToUnix(RALDateTimeToGMT(FIssuedAt)));

    if FIssuer <> '' then
      vJson.Add('iss', FIssuer);

    if FId <> '' then
      vJson.Add('jti', FId);

    if FNotBefore > 0 then
      vJson.Add('nbf', DateTimeToUnix(RALDateTimeToGMT(FNotBefore)));

    if FSubject <> '' then
      vJson.Add('sub', FSubject);

    DelClaim('aud');
    DelClaim('exp');
    DelClaim('iat');
    DelClaim('iss');
    DelClaim('jti');
    DelClaim('nbf');
    DelClaim('sub');

    vInt := 0;
    while vInt < FCustomClaims.Count do
    begin
      vJson.Add(StringRAL(FCustomClaims.Names[vInt]), StringRAL(FCustomClaims.ValueFromIndex[vInt]));
      vInt := vInt + 1;
    end;

    Result := vJson.ToJson;
  finally
    FreeAndNil(vJson);
  end;
end;

procedure TRALJWTParams.CopyClaimsTo(AList: TStrings);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FCustomClaims.Count - 1 do
    AList.Values[FCustomClaims.Names[vInt]] := FCustomClaims.ValueFromIndex[vInt];
end;

function TRALJWTParams.GetClaim(const AKey: StringRAL): StringRAL;
begin
  Result := StringRAL(FCustomClaims.Values[string(AKey)]);
end;

function TRALJWTParams.HasAudience(const AAudience: StringRAL): boolean;
var
  vJson: TRALJSONValue;
  vInt: IntegerRAL;
begin
  Result := FAudience = AAudience;
  if Result or (Copy(Trim(string(FAudience)), 1, 1) <> '[') then
    Exit;
  vJson := nil;
  try
    try
      vJson := TRALJSON.ParseJSON(FAudience);
    except
      Exit;
    end;
    if vJson is TRALJSONArray then
      for vInt := 0 to Pred(TRALJSONArray(vJson).Count) do
        if TRALJSONArray(vJson).Get(vInt).AsString = AAudience then
          Exit(True);
  finally
    vJson.Free;
  end;
end;

procedure TRALJWTParams.Clear;
begin
  FAudience := '';
  FExpiration := 0;
  FIssuedAt := 0;
  FIssuer := '';
  FId := '';
  FNotBefore := 0;
  FSubject := '';
  FCustomClaims.Clear;
end;

procedure TRALJWTParams.SetAsJSON(const AValue: StringRAL);
var
  vParsed: TRALJSONValue;
  vJson: TRALJSONObject;
  vInt: IntegerRAL;
  vName: StringRAL;
  vValue: TRALJSONValue;
begin
  Clear;
  vParsed := TRALJSON.ParseJSON(AValue);
  try
    { the claim set is an object or nothing - see TRALJWTHeader.SetAsJSON }
    if vParsed is TRALJSONObject then
    begin
      vJson := TRALJSONObject(vParsed);
      vInt := 0;
      while vInt < vJson.Count do
      begin
        vName := vJson.GetName(vInt);
        vValue := vJson.Get(vInt);
        if RALSameName(vName, 'aud') then
        begin
          { aud may be an array of audiences: kept as its JSON text, which
            HasAudience reads }
          if vValue.JsonType = rjtArray then
            FAudience := vValue.ToJSON
          else
            FAudience := vValue.AsString;
        end
        else if RALSameName(vName, 'exp') then
        begin
          if vValue.JsonType = rjtNumber then
            FExpiration := RALGMTToDateTime(UnixToDateTime(vValue.AsInteger))
          else
            FExpiration := StrToDateTimeDef(string(vValue.AsString), 0);
        end
        else if RALSameName(vName, 'iat') then
        begin
          if vValue.JsonType = rjtNumber then
            FIssuedAt := RALGMTToDateTime(UnixToDateTime(vValue.AsInteger))
          else
            FIssuedAt := StrToDateTimeDef(string(vValue.AsString), 0);
        end
        else if RALSameName(vName, 'iss') then
        begin
          FIssuer := vValue.AsString;
        end
        else if RALSameName(vName, 'jti') then
        begin
          FId := vValue.AsString;
        end
        else if RALSameName(vName, 'nbf') then
        begin
          if vValue.JsonType = rjtNumber then
            FNotBefore := RALGMTToDateTime(UnixToDateTime(vValue.AsInteger))
          else
            FNotBefore := StrToDateTimeDef(string(vValue.AsString), 0);
        end
        else if RALSameName(vName, 'sub') then
        begin
          FSubject := vValue.AsString;
        end
        else if vValue.JsonType in [rjtObject, rjtArray] then
        begin
          AddClaim(vName, vValue.ToJSON);
        end
        else
        begin
          { an object or an array as its JSON text, the same on both
            compilers }
          if vValue.JsonType in [rjtObject, rjtArray] then
            AddClaim(vName, vValue.ToJSON)
          else
            AddClaim(vName, vValue.AsString);
        end;

        vInt := vInt + 1;
      end;
    end;
  finally
    FreeAndNil(vParsed);
  end;
end;

{ TRALJWT }

constructor TRALJWT.Create;
begin
  inherited;
  FHeader := TRALJWTHeader.Create;
  FPayload := TRALJWTParams.Create;
  FToken := '';
  FSigningInput := '';
  FSignKey := nil;
  FLeeway := 0;
end;

destructor TRALJWT.Destroy;
begin
  FreeAndNil(FHeader);
  FreeAndNil(FPayload);
  inherited;
end;

{ the alg names, filled once at initialization: a name answered from a
  literal is a new copy of it on every call on Delphi, and SetAsJSON asks for
  all eight to recognise the header of every token received }
var
  /// The alg name of each algorithm, filled once at initialization.
  gJWTAlgorithmNames: array[TRALJWTAlgorithm] of StringRAL;

/// Fills gJWTAlgorithmNames.
procedure FillJWTAlgorithmNames;
var
  vAlg: TRALJWTAlgorithm;
begin
  for vAlg := Low(TRALJWTAlgorithm) to High(TRALJWTAlgorithm) do
    case vAlg of
      tjaHSHA384: gJWTAlgorithmNames[vAlg] := 'HS384';
      tjaHSHA512: gJWTAlgorithmNames[vAlg] := 'HS512';
      tjaRS256: gJWTAlgorithmNames[vAlg] := 'RS256';
      tjaRS384: gJWTAlgorithmNames[vAlg] := 'RS384';
      tjaRS512: gJWTAlgorithmNames[vAlg] := 'RS512';
      tjaES256: gJWTAlgorithmNames[vAlg] := 'ES256';
      tjaES384: gJWTAlgorithmNames[vAlg] := 'ES384';
      tjaMLDSA44: gJWTAlgorithmNames[vAlg] := 'ML-DSA-44';
      tjaMLDSA65: gJWTAlgorithmNames[vAlg] := 'ML-DSA-65';
      tjaMLDSA87: gJWTAlgorithmNames[vAlg] := 'ML-DSA-87';
    else
      gJWTAlgorithmNames[vAlg] := 'HS256';
    end;
end;

function RALJWTAlgorithmIsAsymmetric(AAlgorithm: TRALJWTAlgorithm): boolean;
begin
  Result := not (AAlgorithm in [tjaHSHA256, tjaHSHA384, tjaHSHA512]);
end;

class function TRALJWT.AlgorithmName(AAlgorithm: TRALJWTAlgorithm): StringRAL;
begin
  Result := gJWTAlgorithmNames[AAlgorithm];
end;

procedure TRALJWT.SetToken(AValue: StringRAL);
var
  vLen, vEnd, vDot1, vDot2, vInt: IntegerRAL;
  vOk: boolean;
begin
  FToken := '';
  FSigningInput := '';
  { the three segments, split on every dot, except that one dot at the very
    end closes the last segment instead of opening a fourth, empty one.
    Positions here count from 1 }
  vLen := Length(AValue);
  vEnd := vLen;
  if (vLen > 0) and (AValue[POSINISTR + vLen - 1] = '.') then
    Dec(vEnd);
  vDot1 := 0;
  vDot2 := 0;
  vOk := vLen > 0;
  for vInt := 1 to vEnd do
    if AValue[POSINISTR + vInt - 1] = '.' then
    begin
      if vDot1 = 0 then
        vDot1 := vInt
      else if vDot2 = 0 then
        vDot2 := vInt
      else
      begin
        vOk := False;
        Break;
      end;
    end;
  vOk := vOk and (vDot2 > 0);

  if vOk then
  try
    FHeader.AsJSON := TRALBase64.DecodeBuffer(PByte(Pointer(AValue)), vDot1 - 1);
    FPayload.AsJSON := TRALBase64.DecodeBuffer(PByte(Pointer(AValue)) + vDot1,
      vDot2 - vDot1 - 1);
    FToken := AValue;
    FSigningInput := Copy(AValue, POSINISTR, vDot2 - 1);
    FSignature := Copy(AValue, POSINISTR + vDot2, vEnd - vDot2);
  except
    { a segment that is not base64, or not JSON: not a token, like a text
      without its three segments (a Bearer of garbage is a 401, not a 500) }
    vOk := False;
  end;

  if not vOk then
  begin
    { not a token, so nothing of the previous one may stay (a malformed text
      must not come back valid with the claims of a good token). The header
      keeps its Algorithm, which is the caller's configuration }
    FToken := '';
    FPayload.Clear;
    FSigningInput := '';
    FSignature := '';
  end;
end;

function TRALJWT.SignInput(const AInput: StringRAL): StringRAL;
var
  vHash: TRALHashBase;
  vDigest: TBytes;
begin
  case FHeader.Algorithm of
    tjaHSHA256, tjaHSHA384, tjaHSHA512:
    begin
      if FHeader.Algorithm = tjaHSHA256 then
      begin
        vHash := TRALSHA2_32.Create;
        TRALSHA2_32(vHash).Version := rsv256;
      end
      else
      begin
        vHash := TRALSHA2_64.Create;
        if FHeader.Algorithm = tjaHSHA384 then
          TRALSHA2_64(vHash).Version := rsv384
        else
          TRALSHA2_64(vHash).Version := rsv512;
      end;
      try
        { the incremental HMAC over the text where it is, and the digest
          written as base64url at once, with no stream and no conversion. It
          refuses what HMACAsString refuses, in the same order }
        if AInput = '' then
          raise ERALException.Create(ecHMACEmptyText);
        if FSignSecretKey = '' then
          raise ERALException.Create(ecCryptEmptyKey);
        vHash.HMACBegin(StringToBytesUTF8(FSignSecretKey));
        vHash.HMACUpdate(Pointer(AInput), Length(AInput));
        vDigest := vHash.HMACEnd;
        Result := TRALBase64.EncodeUrl(PByte(Pointer(vDigest)), Length(vDigest));
      finally
        FreeAndNil(vHash);
      end;
    end;
    tjaRS256, tjaES256:
    begin
      if FSignKey = nil then
        raise ERALException.Create(ecJWSNoPrivateKey);
      Result := RALBase64UrlEncode(FSignKey.Sign(AInput, jdSHA256));
    end;
    tjaRS384, tjaES384:
    begin
      if FSignKey = nil then
        raise ERALException.Create(ecJWSNoPrivateKey);
      Result := RALBase64UrlEncode(FSignKey.Sign(AInput, jdSHA384));
    end;
    tjaMLDSA44, tjaMLDSA65, tjaMLDSA87:
    begin
      if FSignKey = nil then
        raise ERALException.Create(ecJWSNoPrivateKey);
      { the key says the size; a key of another one signs nothing here }
      if (FSignKey.KeyType <> jktAKP) or
         (FSignKey.Algorithm <> gJWTAlgorithmNames[FHeader.Algorithm]) then
        raise ERALException.Create(ecJWSInvalidKey);
      Result := RALBase64UrlEncode(FSignKey.Sign(AInput, jdSHA256));
    end;
  else
    begin
      if FSignKey = nil then
        raise ERALException.Create(ecJWSNoPrivateKey);
      Result := RALBase64UrlEncode(FSignKey.Sign(AInput, jdSHA512));
    end;
  end;
end;

procedure TRALJWT.SetHeader(const AValue: TRALJWTHeader);
begin
  RALAssignOwned(FHeader, AValue);
end;

procedure TRALJWT.SetPayload(const AValue: TRALJWTParams);
begin
  RALAssignOwned(FPayload, AValue);
end;

function TRALJWT.CreateToken(AHeader, APayload: StringRAL;
  var ASignature: StringRAL): StringRAL;
var
  vStr: StringRAL;
begin
  // JSON writers may escape / as \/
  AHeader := StringRAL(StringReplace(string(AHeader), '\/', '/', [rfReplaceAll]));
  APayload := StringRAL(StringReplace(string(APayload), '\/', '/', [rfReplaceAll]));

  vStr := TRALBase64.Encode(AHeader);
  vStr := TRALBase64.ToBase64Url(vStr);

  Result := vStr + '.';

  vStr := TRALBase64.Encode(APayload);
  vStr := TRALBase64.ToBase64Url(vStr);

  Result := Result + vStr;

  ASignature := SignInput(Result);

  Result := Result + '.' + ASignature;
end;

function TRALJWT.GetToken: StringRAL;
begin
  Result := CreateToken(FHeader.AsJSON, FPayload.AsJSON, FSignature);
end;

function TRALJWT.IsValidSignature: boolean;
var
  vDigest: TRALJWSDigest;

  { the signature segment as bytes; text that is no base64url is no signature }
  function SignatureBytes: TBytes;
  begin
    try
      Result := RALBase64UrlDecode(FSignature);
    except
      SetLength(Result, 0);
    end;
  end;

begin
  Result := False;
  if (FSigningInput = '') or (FSignature = '') or (not FHeader.AlgorithmKnown) then
    Exit;
  case FHeader.Algorithm of
    tjaHSHA256, tjaHSHA384, tjaHSHA512:
      { constant time: the signature is the secret here }
      Result := RALSameSecret(SignInput(FSigningInput), FSignature);
  else
    begin
      if FSignKey = nil then
        Exit;
      { a post-quantum key verifies only the algorithm it was made for }
      if FHeader.Algorithm in [tjaMLDSA44, tjaMLDSA65, tjaMLDSA87] then
      begin
        Result := (FSignKey.KeyType = jktAKP) and
          (FSignKey.Algorithm = gJWTAlgorithmNames[FHeader.Algorithm]) and
          FSignKey.Verify(FSigningInput, SignatureBytes, jdSHA256);
        Exit;
      end;
      if FSignKey.KeyType = jktAKP then
        Exit;
      case FHeader.Algorithm of
        tjaRS384, tjaES384: vDigest := jdSHA384;
        tjaRS512: vDigest := jdSHA512;
      else
        vDigest := jdSHA256;
      end;
      { RS* with an EC key or ES* with an RSA key is refused: a key belongs to
        one algorithm family }
      if (FHeader.Algorithm in [tjaRS256, tjaRS384, tjaRS512]) <>
         (FSignKey.KeyType = jktRSA) then
        Exit;
      Result := FSignKey.Verify(FSigningInput, SignatureBytes, vDigest);
    end;
  end;
end;

function TRALJWT.IsValidToken(const AValue: StringRAL): boolean;
var
  vAlgorithm: TRALJWTAlgorithm;
  vNow: TDateTime;
begin
  Result := False;
  if (RALTrim(AValue) = '') and (RALTrim(FToken) = '') then
    Exit;

  { the algorithm is the one this instance was set to, never the one the token
    names: a token saying HS256 to a server expecting RS256 would otherwise be
    checked with the public key as an HMAC secret }
  vAlgorithm := FHeader.Algorithm;

  if AValue <> '' then
    Token := AValue;

  { SetToken leaves FToken empty for anything that is not three segments }
  if FToken = '' then
    Exit;

  if (vAlgorithm <> FHeader.Algorithm) or (not IsValidSignature) then
    Exit;

  vNow := Now;
  if (FPayload.Expiration > 0) and
     (IncSecond(FPayload.Expiration, FLeeway) < vNow) then
    Exit;
  if (FPayload.NotBefore > 0) and (IncSecond(FPayload.NotBefore, -FLeeway) > vNow) then
    Exit;
  if (FPayload.NotBefore > 0) and (FPayload.Expiration > 0) and
     (FPayload.Expiration < FPayload.NotBefore) then
    Exit;
  Result := True;
end;

{ TRALAuthBasic }

procedure TRALAuthBasic.SetAuthString(const AValue: StringRAL);
var
  vString: StringRAL;
  vInt: IntegerRAL;
begin
  FAuthString := AValue;
  FUserName := '';
  FPassword := '';
  { credentials that are not base64 are no credentials: a 401, as for a
    wrong password, and not the 500 the decoder's exception would give }
  try
    vString := TRALBase64.DecodeText(FAuthString);
  except
    vString := '';
  end;
  vInt := Pos(StringRAL(':'), vString);
  if vInt > 0 then begin
    FUserName := Copy(vString, 1, vInt - 1);
    FPassword := Copy(vString, vInt + 1, Length(vString));
  end;
end;

initialization
  FillJWTAlgorithmNames;

end.
