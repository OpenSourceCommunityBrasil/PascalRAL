{ Digest authentication (RFC 7616, compatible with RFC 2617): the server
  plugin and the client authenticator. }
unit RALDigest;

{ The nonce is its own timestamp plus an HMAC with the plugin's secret: checked by
  recomputing, recognised when old (stale=true). qop=auth-int is not offered. }

interface

uses
  Classes, SysUtils, DateUtils, SyncObjs,
  RALTypes, RALConsts, RALTools, RALToken, RALJWS, RALHashBase, RALSHA2_32,
  RALRequest, RALResponse, RALParams, RALPlugin, RALAuthBase;

type
  { Credentials of AUserName (as sent; the hash of it when AUserHash). Fill
    APassword, or AHA1 = TRALDigest.HashA1(...) to keep no password in clear. }
  TRALOnDigestCredential = procedure(ARequest: TRALRequest; const AUserName,
    ARealm: StringRAL; AUserHash: boolean; var APassword, AHA1: StringRAL) of object;

  { Digest authenticator of a server: one challenge per algorithm in
    Algorithms, the strongest first. }
  TRALServerDigest = class(TRALAuthServer)
  private
    FAlgorithms: TRALDigestAlgorithms;
    /// Unix second of the last PruneUsed.
    FLastPrune: Int64RAL;
    /// Guards FUsed.
    FLock: TCriticalSection;
    FNonceLifetime: IntegerRAL;
    FOnGetCredential: TRALOnDigestCredential;
    FOnGetRoles: TRALOnGetRoles;
    /// The opaque value of every challenge.
    FOpaque: StringRAL;
    FPassword: StringRAL;
    FRealm: StringRAL;
    FReplayProtection: boolean;
    /// Random key of the nonce HMAC.
    FSecret: StringRAL;
    FSessionAlgorithms: boolean;
    /// Nonces seen (sorted), with the last nc of each in Objects (ReplayProtection).
    FUsed: TStringList;
    FUserHash: boolean;
    FUserName: StringRAL;

    /// True when the nonce is one of ours; AStale when it is, but too old.
    function CheckNonce(const ANonce: StringRAL; out AStale: boolean): boolean;
    /// True when ANC is above the last one seen for ANonce; records it.
    function CheckReplay(const ANonce: StringRAL; ANC: Int64RAL): boolean;
    /// A new nonce: timestamp and its HMAC.
    function NewNonce: StringRAL;
    /// HMAC of ATimestamp with the secret.
    function NonceSignature(const ATimestamp: StringRAL): StringRAL;
    /// Timestamp of ANonce; 0 when it is not one.
    function NonceTime(const ANonce: StringRAL): Int64RAL;
    /// Drops the nonces of FUsed that expired, at most once a second.
    procedure PruneUsed;
    /// Answers 401 with the challenges; AStale adds stale=true.
    procedure Refuse(AResponse: TRALResponse; AStale: boolean);
  public
    constructor Create(AOwner: TComponent); overload; override;
    /// A Digest authenticator; the overload takes the one user and password.
    constructor Create(AOwner: TComponent; const AUser: StringRAL;
      const APassword: StringRAL); reintroduce; overload;
    destructor Destroy; override;

    { The base rule, except a stale nonce: the credentials were right, only
      the nonce was old, and that is no guess. }
    function AttemptOf(ARequest: TRALRequest; AResponse: TRALResponse;
      AResult: TRALAuthResult; AOnOwnRoute: boolean): TRALAuthAttempt; override;
    /// Validation process of the authentication is made here
    procedure Validate(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    { The hashes offered, one challenge each: SHA-512-256, SHA-256, MD5 in
      that order of preference. }
    property Algorithms: TRALDigestAlgorithms read FAlgorithms write FAlgorithms
      default [tdaSHA2_256, tdaMD5];
    /// Seconds a nonce is good for; after it the client is told stale=true
    property NonceLifetime: IntegerRAL read FNonceLifetime write FNonceLifetime
      default 300;
    /// Gives the password, or H(A1), of a user (see TRALOnDigestCredential).
    property OnGetCredential: TRALOnDigestCredential read FOnGetCredential
      write FOnGetCredential;
    { Fired after the user was accepted, to fill the roles of ARequest.Identity
      (route Roles, policies); the name and scheme are already there. }
    property OnGetRoles: TRALOnGetRoles read FOnGetRoles write FOnGetRoles;
    { Single-user shortcut, as in TRALServerBasicAuth; OnGetCredential takes
      precedence. }
    property Password: StringRAL read FPassword write FPassword;
    /// Realm of the challenges, part of the hash.
    property Realm: StringRAL read FRealm write FRealm;
    /// Refuses a request that repeats an nc already seen with its nonce
    property ReplayProtection: boolean read FReplayProtection write FReplayProtection
      default True;
    /// Offers the -sess variants (MD5-sess, SHA-256-sess...) instead
    property SessionAlgorithms: boolean read FSessionAlgorithms
      write FSessionAlgorithms default False;
    /// Asks the client to send H(user:realm) instead of the user name
    property UserHash: boolean read FUserHash write FUserHash default False;
    /// Single-user shortcut, with Password.
    property UserName: StringRAL read FUserName write FUserName;
  end;

  /// Digest authenticator for client components
  TRALClientDigest = class(TRALAuthClient)
  private
    /// The challenge answered and the nc count.
    FDigest: TRALDigest;

    function GetDigestParams: TRALDigestParams;
    function GetPassword: StringRAL;
    function GetUserName: StringRAL;
    procedure SetPassword(const AValue: StringRAL);
    procedure SetUserName(const AValue: StringRAL);
  public
    constructor Create(AOwner: TComponent); overload; override;
    /// A Digest authenticator; the overload takes the user and password.
    constructor Create(AOwner: TComponent; const AUser: StringRAL;
      const APassword: StringRAL); reintroduce; overload;
    destructor Destroy; override;

    { Takes the nonce of the 401: the strongest Digest challenge this class
      can answer. False when there is none, or when the same nonce came
      back without stale=true - the credentials are wrong, and sending them
      again would only count one more failure. }
    function HandleChallenge(ARequest: TRALRequest; AResponse: TRALResponse): boolean; override;
    /// There is a nonce to answer
    function IsAuthenticated: boolean; override;
    procedure SetAuthHeader(AVars: TStringList; AParams: TRALParams); override;

    { The challenge being answered. The object is rewritten by every 401:
      hold Lock while reading it from another thread. }
    property DigestParams: TRALDigestParams read GetDigestParams;
  published
    /// Password of the user.
    property Password: StringRAL read GetPassword write SetPassword;
    /// User sent.
    property UserName: StringRAL read GetUserName write SetUserName;
  end;

implementation

{ Whether the query string AQuery of a signed uri holds exactly the query
  params of ARequest: decoded by the same reader, in any order. }
function SameQuery(const AQuery: StringRAL; ARequest: TRALRequest): boolean;
var
  vParams: TRALParams;
  vSigned, vArrived: TStringList;
  vInt: IntegerRAL;
  vParam: TRALParam;
begin
  vParams := TRALParams.Create;
  vSigned := TStringList.Create;
  vArrived := TStringList.Create;
  try
    vSigned.CaseSensitive := True;
    vArrived.CaseSensitive := True;
    // the reader TRALRequest.Query files a query string with
    if AQuery <> '' then
      vParams.AppendParamsText(AQuery, rpkQUERY);
    for vInt := 0 to vParams.Count - 1 do
    begin
      vParam := vParams.Index[vInt];
      if vParam.Kind = rpkQUERY then
        vSigned.Add(string(vParam.ParamName + '=' + vParam.AsString));
    end;
    for vInt := 0 to ARequest.Params.Count - 1 do
    begin
      vParam := ARequest.Params.Index[vInt];
      if vParam.Kind = rpkQUERY then
        vArrived.Add(string(vParam.ParamName + '=' + vParam.AsString));
    end;
    vSigned.Sort;
    vArrived.Sort;
    Result := vSigned.Text = vArrived.Text;
  finally
    vArrived.Free;
    vSigned.Free;
    vParams.Free;
  end;
end;

/// The request-target of a full URL: path and query, as the request line has it.
function RequestTarget(const AURL: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := AURL;
  vInt := Pos(StringRAL('://'), Result);
  if vInt > 0 then
  begin
    Delete(Result, 1, vInt + 2);
    vInt := Pos(StringRAL('/'), Result);
    if vInt > 0 then
      Result := Copy(Result, vInt, Length(Result))
    else
      Result := '/';
  end;
  if Result = '' then
    Result := '/';
end;

/// Unix time in seconds (UTC).
function UnixNow: Int64RAL;
begin
  Result := DateTimeToUnix(RALDateTimeToGMT(Now));
end;

{ TRALServerDigest }

constructor TRALServerDigest.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  SetAuthType(ratDigest);
  FAlgorithms := [tdaSHA2_256, tdaMD5];
  FLock := TCriticalSection.Create;
  FNonceLifetime := 300;
  FRealm := 'RAL';
  FReplayProtection := True;
  FSessionAlgorithms := False;
  FUserHash := False;
  { per instance and never written anywhere: a restart invalidates the nonces
    in flight, and the clients simply get a new one with the next 401 }
  FSecret := RALBase64UrlEncode(RandomBytes(32));
  FOpaque := RALBase64UrlEncode(RandomBytes(16));
  FUsed := TStringList.Create;
  FUsed.Sorted := True;
  FUsed.CaseSensitive := True;
  FUsed.Duplicates := dupIgnore;
end;

constructor TRALServerDigest.Create(AOwner: TComponent; const AUser,
  APassword: StringRAL);
begin
  Create(AOwner);
  FUserName := AUser;
  FPassword := APassword;
end;

destructor TRALServerDigest.Destroy;
begin
  FreeAndNil(FUsed);
  FreeAndNil(FLock);
  inherited Destroy;
end;

function TRALServerDigest.CheckNonce(const ANonce: StringRAL;
  out AStale: boolean): boolean;
var
  vInt: IntegerRAL;
  vTime: Int64RAL;
begin
  Result := False;
  AStale := False;
  vInt := Pos(StringRAL('.'), ANonce);
  if vInt <= 1 then
    Exit;
  if not RALSameSecret(NonceSignature(Copy(ANonce, 1, vInt - 1)),
     Copy(ANonce, vInt + 1, Length(ANonce))) then
    Exit;
  vTime := NonceTime(ANonce);
  if vTime <= 0 then
    Exit;
  Result := True;
  AStale := (UnixNow - vTime > FNonceLifetime) or (vTime - UnixNow > 60);
end;

function TRALServerDigest.CheckReplay(const ANonce: StringRAL; ANC: Int64RAL): boolean;
var
  vInt: IntegerRAL;
begin
  { nc is 8 hex digits (RFC 7616 3.4): it fits the pointer of Objects on every
    platform }
  if (ANC <= 0) or (ANC > $FFFFFFFF) then
  begin
    Result := False;
    Exit;
  end;
  FLock.Acquire;
  try
    PruneUsed;
    // a binary search: this runs for every request
    if FUsed.Find(string(ANonce), vInt) then
    begin
      Result := ANC > Int64RAL(NativeUInt(FUsed.Objects[vInt]));
      if Result then
        FUsed.Objects[vInt] := TObject(NativeUInt(ANC));
    end
    else
    begin
      Result := True;
      FUsed.AddObject(string(ANonce), TObject(NativeUInt(ANC)));
    end;
  finally
    FLock.Release;
  end;
end;

function TRALServerDigest.NewNonce: StringRAL;
var
  vStamp: StringRAL;
  vRandom: TBytes;
  vInt: IntegerRAL;
begin
  { the timestamp alone repeated within a second: two 401s in the same second
    handed out the same nonce, the client started nc over at 1, and the replay
    cache refused it. A random part makes every nonce new; the signature
    covers both }
  vStamp := StringRAL(LowerCase(IntToHex(UnixNow, 12)));
  vRandom := RandomBytes(8);
  for vInt := 0 to High(vRandom) do
    vStamp := vStamp + StringRAL(LowerCase(IntToHex(vRandom[vInt], 2)));
  Result := vStamp + '.' + NonceSignature(vStamp);
end;

function TRALServerDigest.NonceSignature(const ATimestamp: StringRAL): StringRAL;
var
  vHash: TRALSHA2_32;
begin
  vHash := TRALSHA2_32.Create;
  try
    vHash.Version := rsv256;
    vHash.OutputType := rhotBase64Url;
    Result := vHash.HMACAsString(ATimestamp + ':' + FRealm, FSecret);
  finally
    vHash.Free;
  end;
end;

function TRALServerDigest.NonceTime(const ANonce: StringRAL): Int64RAL;
var
  vInt: IntegerRAL;
begin
  { the first 12 hex digits are the timestamp; the random part follows }
  Result := 0;
  vInt := Pos(StringRAL('.'), ANonce);
  if vInt > 12 then
    Result := StrToInt64Def(string('$' + Copy(ANonce, 1, 12)), 0);
end;

procedure TRALServerDigest.PruneUsed;
var
  vInt: IntegerRAL;
  vLimit, vNow: Int64RAL;
begin
  // under FLock
  if FUsed.Count = 0 then
    Exit;
  vNow := UnixNow;
  if vNow = FLastPrune then
    Exit;
  FLastPrune := vNow;
  { a nonce past its lifetime is answered stale anyway, before its nc is ever
    looked at: its entry can go }
  vLimit := vNow - FNonceLifetime - 60;
  for vInt := Pred(FUsed.Count) downto 0 do
    if NonceTime(StringRAL(FUsed[vInt])) < vLimit then
      FUsed.Delete(vInt);
end;

function TRALServerDigest.AttemptOf(ARequest: TRALRequest; AResponse: TRALResponse;
  AResult: TRALAuthResult; AOnOwnRoute: boolean): TRALAuthAttempt;
var
  vParam: TRALParam;
begin
  Result := inherited AttemptOf(ARequest, AResponse, AResult, AOnOwnRoute);
  if Result = raaFailed then
  begin
    vParam := AResponse.Params.GetKind['WWW-Authenticate', rpkHEADER];
    if (vParam <> nil) and (Pos(StringRAL('stale=true'), vParam.AsString) > 0) then
      Result := raaNone;
  end;
end;

procedure TRALServerDigest.Refuse(AResponse: TRALResponse; AStale: boolean);
const
  cOrder: array[0..2] of TRALDigestAlgorithm = (tdaSHA2_512, tdaSHA2_256, tdaMD5);
var
  vInt: IntegerRAL;
  vNonce, vText: StringRAL;
begin
  if AResponse.StatusCode < HTTP_BadRequest then
    AResponse.Answer(HTTP_Unauthorized);

  { one challenge per algorithm, the strongest first, all with the same nonce:
    a client takes the first it can answer (RFC 7616 3.7) }
  vNonce := NewNonce;
  for vInt := 0 to High(cOrder) do
    if cOrder[vInt] in FAlgorithms then
    begin
      vText := 'Digest realm=' + RALQuoteString(FRealm) + ', qop="auth"' +
        ', algorithm=' + TRALDigest.AlgorithmName(cOrder[vInt], FSessionAlgorithms) +
        ', nonce=' + RALQuoteString(vNonce) + ', opaque=' + RALQuoteString(FOpaque);
      if AStale then
        vText := vText + ', stale=true';
      if FUserHash then
        vText := vText + ', userhash=true';
      vText := vText + ', charset=UTF-8';
      RALAddChallenge(AResponse, vText);
    end;
end;

procedure TRALServerDigest.Validate(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vList: TStringList;
  vUser, vRealm, vNonce, vNC, vCNonce, vQop, vURI, vPath, vQuery, vTarget: StringRAL;
  vPassword, vHA1, vExpected: StringRAL;
  vAlgorithm: TRALDigestAlgorithm;
  vSess, vStale, vIsHash: boolean;
  vInt: IntegerRAL;
begin
  AResponse.StatusCode := HTTP_OK;
  if ARequest.Authorization.AuthType <> ratDigest then
  begin
    Refuse(AResponse, False);
    Exit;
  end;

  vList := TStringList.Create;
  try
    RALParseAuthParams(ARequest.Authorization.AuthString, vList);

    vUser := StringRAL(vList.Values['username']);
    vRealm := StringRAL(vList.Values['realm']);
    vNonce := StringRAL(vList.Values['nonce']);
    vNC := StringRAL(LowerCase(vList.Values['nc']));
    vCNonce := StringRAL(vList.Values['cnonce']);
    vQop := StringRAL(vList.Values['qop']);
    vURI := StringRAL(vList.Values['uri']);
    vIsHash := SameText(vList.Values['userhash'], 'true');

    vAlgorithm := tdaMD5;
    vSess := False;
    if (vList.Values['algorithm'] <> '') and
       not TRALDigest.ParseAlgorithm(StringRAL(vList.Values['algorithm']), vAlgorithm, vSess) then
    begin
      Refuse(AResponse, False);
      Exit;
    end;

    { only what this server offered: its realm, its algorithms, qop=auth, and
      the request it is looking at - a response computed for another uri or
      another opaque is not an answer to this request }
    vPath := vURI;
    vQuery := '';
    vInt := Pos(StringRAL('?'), vPath);
    if vInt > 0 then
    begin
      vQuery := Copy(vPath, vInt + 1, Length(vPath));
      vPath := Copy(vPath, 1, vInt - 1);
    end;
    { the uri is the request-target (RFC 7616 3.4.6): the path as it arrived,
      PathBase and version included, and the query the handler will read - a
      query changed on the way no longer matches the uri the hash covers }
    vTarget := ARequest.OriginalPath;
    if vTarget = '' then
      vTarget := ARequest.Query;
    if (vUser = '') or (vRealm <> FRealm) or (not (vAlgorithm in FAlgorithms)) or
       (vSess <> FSessionAlgorithms) or (vQop <> 'auth') or (vNC = '') or
       (vCNonce = '') or (vIsHash <> FUserHash) or
       (not RALSameName(FixRoute(vPath), FixRoute(vTarget))) or
       (not SameQuery(vQuery, ARequest)) or
       (StringRAL(vList.Values['opaque']) <> FOpaque) then
    begin
      Refuse(AResponse, False);
      Exit;
    end;

    if not CheckNonce(vNonce, vStale) then
    begin
      Refuse(AResponse, False);
      Exit;
    end;

    vPassword := '';
    vHA1 := '';
    if Assigned(FOnGetCredential) then
      FOnGetCredential(ARequest, vUser, vRealm, vIsHash, vPassword, vHA1)
    else if (FUserName <> '') and
      ((vIsHash and RALSameSecret(vUser, TRALDigest.UserHashOf(vAlgorithm, FUserName,
        FRealm))) or ((not vIsHash) and RALSameSecret(vUser, FUserName))) then
    begin
      vUser := FUserName;
      vPassword := FPassword;
    end;

    if vHA1 = '' then
    begin
      if vPassword = '' then
      begin
        Refuse(AResponse, False);
        Exit;
      end;
      vHA1 := TRALDigest.HashA1(vAlgorithm, vUser, FRealm, vPassword);
    end;

    vExpected := TRALDigest.ResponseFor(vAlgorithm, vSess, StringRAL(LowerCase(string(vHA1))), vNonce,
      vNC, vCNonce, vQop, RALMethodToHTTPMethod(ARequest.Method), vURI);
    if not RALSameSecret(vExpected, StringRAL(LowerCase(vList.Values['response']))) then
    begin
      Refuse(AResponse, False);
      Exit;
    end;

    { the credentials are right: an old nonce is only stale, and the client
      renews it without counting a failure }
    if vStale then
    begin
      Refuse(AResponse, True);
      Exit;
    end;

    if FReplayProtection and
       not CheckReplay(vNonce, StrToInt64Def(string('$' + vNC), 0)) then
    begin
      Refuse(AResponse, False);
      Exit;
    end;

    { who logged in, for route Roles and policies }
    ARequest.Identity.Clear;
    ARequest.Identity.AuthScheme := ratDigest;
    ARequest.Identity.Name := vUser;
    if Assigned(FOnGetRoles) then
      FOnGetRoles(ARequest, vUser, ARequest.Identity);
  finally
    vList.Free;
  end;
end;

{ TRALClientDigest }

constructor TRALClientDigest.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  SetAuthType(ratDigest);
  FDigest := TRALDigest.Create;
end;

constructor TRALClientDigest.Create(AOwner: TComponent; const AUser,
  APassword: StringRAL);
begin
  Create(AOwner);
  FDigest.UserName := AUser;
  FDigest.Password := APassword;
end;

destructor TRALClientDigest.Destroy;
begin
  FreeAndNil(FDigest);
  inherited Destroy;
end;

function TRALClientDigest.GetDigestParams: TRALDigestParams;
begin
  Result := FDigest.Params;
end;

function TRALClientDigest.GetPassword: StringRAL;
begin
  Result := FDigest.Password;
end;

function TRALClientDigest.GetUserName: StringRAL;
begin
  Result := FDigest.UserName;
end;

function TRALClientDigest.HandleChallenge(ARequest: TRALRequest;
  AResponse: TRALResponse): boolean;
const
  cOrder: array[0..2] of TRALDigestAlgorithm = (tdaSHA2_512, tdaSHA2_256, tdaMD5);
var
  vList: TStringList;
  vReader: TRALDigest;
  vBest, vRank, vOrder, vInt: IntegerRAL;
  vOldNonce: StringRAL;
  vParam: TRALParam;
begin
  Result := False;
  vParam := AResponse.Params.GetKind['WWW-Authenticate', rpkHEADER];
  if vParam = nil then
    Exit;

  vList := TStringList.Create;
  vReader := TRALDigest.Create;
  try
    RALSplitChallenges(vParam.AsString, vList);
    vBest := -1;
    vRank := MaxInt;
    for vInt := 0 to Pred(vList.Count) do
      if vReader.Load(StringRAL(vList.Strings[vInt])) then
        for vOrder := 0 to High(cOrder) do
          if (cOrder[vOrder] = vReader.Params.Algorithm) and (vOrder < vRank) then
          begin
            vRank := vOrder;
            vBest := vInt;
          end;
    if vBest < 0 then
      Exit;

    vReader.Load(StringRAL(vList.Strings[vBest]));
    vOldNonce := FDigest.Params.Nonce;
    { the nonce the credentials were just refused with, and not stale: they
      are wrong, and one more try is one more failure counted against them }
    if (vOldNonce <> '') and (vOldNonce = vReader.Params.Nonce) and
       (not vReader.Params.Stale) then
      Exit;
    FDigest.Params.Assign(vReader.Params);
    FDigest.Params.NC := 0;
    Result := True;
  finally
    vReader.Free;
    vList.Free;
  end;
end;

function TRALClientDigest.IsAuthenticated: boolean;
begin
  Lock;
  try
    Result := FDigest.Params.Nonce <> '';
  finally
    Unlock;
  end;
end;

procedure TRALClientDigest.SetAuthHeader(AVars: TStringList; AParams: TRALParams);
var
  vValue: StringRAL;
begin
  { nc counts the requests made with the nonce, across every client sharing
    this authenticator: it is taken and the header built in one go under the
    lock, or two threads send the same nc and the server refuses one as a
    replay }
  Lock;
  try
    if FDigest.Params.Nonce = '' then
      Exit;
    FDigest.Params.NC := FDigest.Params.NC + 1;
    FDigest.Method := StringRAL(AVars.Values['method']);
    FDigest.URL := RequestTarget(StringRAL(AVars.Values['url']));
    vValue := FDigest.Authorization;
  finally
    Unlock;
  end;
  AParams.AddParam('Authorization', vValue, rpkHEADER);
end;

procedure TRALClientDigest.SetPassword(const AValue: StringRAL);
begin
  FDigest.Password := AValue;
end;

procedure TRALClientDigest.SetUserName(const AValue: StringRAL);
begin
  FDigest.UserName := AValue;
end;

end.
