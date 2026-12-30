/// Base classes of every authenticator: the client contract and the server plugin.
unit RALAuthBase;

interface

uses
  Classes, SysUtils, SyncObjs,
  RALConsts, RALTypes, RALRoutes, RALTools, RALRequest, RALParams, RALResponse,
  RALCustomObjects, RALPlugin, RALToken;

type
  /// Fires before a client asks for a token, with the token request.
  TRALOnBeforeGetToken = procedure(ARequest: TRALRequest) of object;

  { Fills the roles (and anything else) of AIdentity for the user AUserName that
    a Basic or Digest authenticator just accepted. }
  TRALOnGetRoles = procedure(ARequest: TRALRequest; const AUserName: StringRAL;
    AIdentity: TRALIdentity) of object;

  /// Base class of authenticators
  TRALAuthentication = class(TRALComponent)
  private
    FAuthType: TRALAuthTypes;
  protected
    /// Sets the scheme (descendants only).
    procedure SetAuthType(AType: TRALAuthTypes);
  public
    constructor Create(AOwner: TComponent); override;

    /// The scheme.
    property AuthType: TRALAuthTypes read FAuthType;
  end;

  { How a client authenticator reaches the network: the requests of its own
    (a token request) go through the same engine, BaseURL and TLS policy as
    the request being authenticated. TRALClient hands one to Prepare. }
  TRALAuthTransport = class
  public
    { Makes the authenticated request fail with AMessage: a provider's error,
      a token that could not be read. The client raises it. }
    procedure Fail(AResponse: TRALResponse; const AMessage: StringRAL); virtual; abstract;
    { Makes the authenticated request fail the way ASource failed - a
      request of the authenticator's own that never got an answer. }
    procedure FailWith(AResponse, ASource: TRALResponse); virtual; abstract;
    /// A request for the authenticator to send.
    function NewRequest: TRALRequest; virtual; abstract;
    /// A response for the answer.
    function NewResponse: TRALResponse; virtual; abstract;
    { Sends ARequest to AURL; returns the ErrorCode, zero when an HTTP answer
      came (whatever its status). }
    function Send(const AURL: StringRAL; ARequest: TRALRequest;
      AResponse: TRALResponse; AMethod: TRALMethod): IntegerRAL; virtual; abstract;
    { The URL of ARoute on the server being called; an absolute URL
      (http:// or https://, a provider on another host) is returned as is. }
    function URL(const ARoute: StringRAL): StringRAL; virtual; abstract;
  end;

  { Base class of client components' Authenticator
    One authenticator is meant to be SHARED by several clients - Authentication
    takes a FreeNotification, never ownership - so whatever an authenticator
    keeps between requests is touched by every thread those clients run on.
    Lock/Unlock is that guard, and it lives here rather than on TRALClient
    because a per-client lock cannot serialise what the clients share. }
  TRALAuthClient = class(TRALAuthentication)
  private
    FAutoGetToken: boolean;
    /// The lock of Lock and Unlock.
    FCritAuth: TCriticalSection;
    FOnBeforeGetToken: TRALOnBeforeGetToken;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { The server answered 401 (AResponse, with its WWW-Authenticate) to
      ARequest, as it was sent. The authenticator drops or updates what it
      holds and says whether the request is worth sending once more. Called
      under Lock, only with AutoGetToken on. }
    function HandleChallenge(ARequest: TRALRequest; AResponse: TRALResponse): boolean; virtual;
    { Whether the scheme has what it needs to authenticate a request - a
      token, a nonce. When it has not and AutoGetToken is on, Prepare runs. }
    function IsAuthenticated: boolean; virtual;
    { Serialises everything that reads or writes the authenticator's own state.
      Reentrant, like the critical section behind it: the client holds it
      around the whole token fetch, and the SetToken that ends the fetch takes
      it again on the same thread. }
    procedure Lock;
    { Obtains what the scheme needs before a request (a token), through
      ATransport. AVars holds the method and url of the request. Returns 0,
      or the ErrorCode of a failure already written to AResponse. Called
      under Lock. }
    function Prepare(ATransport: TRALAuthTransport; AVars: TStringList;
      AResponse: TRALResponse): IntegerRAL; virtual;
    /// Writes the Authorization of the request (AParams) - every request
    procedure SetAuthHeader(AVars: TStringList; AParams: TRALParams); virtual; abstract;
    /// Releases the lock Lock took.
    procedure Unlock;

    /// Fires before the token request goes out.
    property OnBeforeGetToken: TRALOnBeforeGetToken read FOnBeforeGetToken
      write FOnBeforeGetToken;
  published
    /// Sets if client will attempt to automatically ask for token from request
    property AutoGetToken: boolean read FAutoGetToken write FAutoGetToken;
  end;

  /// Base class of server components' Authenticator

  { Authentication is a plugin of the server: in the plugin loop it answers the
    route of its own (the JWT token route, offered in ppResolveRoute) and, for
    every other route, authenticates the methods the route does not skip
    (SkipAuthMethods) - with no authentication plugin, nothing is skipped
    because nothing is asked. The verdict goes through Host.Authenticate, which
    tells the ppAuthResult plugins (brute force) before any module runs.
    TRALServer.Authentication adds it to the server's plugins, and so does its
    own Server property - the way to link a second one (Basic and Digest
    together); the scheme-specific work stays in Validate and BeforeValidate. }
  TRALAuthServer = class(TRALPlugin)
  private
    FAuthType: TRALAuthTypes;
  protected
    class function DefaultPriority: IntegerRAL; override;
    function GetAuthRoute: TRALBaseRoute; virtual;
    function Phases: TRALPluginPhases; override;
    procedure SetAuthRoute(ARoute : TRALBaseRoute); virtual;
    /// Sets the scheme (descendants only).
    procedure SetAuthType(AType: TRALAuthTypes);
  public
    constructor Create(AOwner: TComponent); override;

    { Answers a request the server refused (AResult arUnauthorized or arForbidden)
      in a form of this scheme, a SOAP fault for instance, and returns True; False
      (the default) leaves the plain 401 or 403. Every authenticator of the server
      is asked, in linking order, until one answers. }
    function AnswerRefusal(ARequest: TRALRequest; AResponse: TRALResponse;
      AResult: TRALAuthResult): boolean; virtual;
    { Always True: IncludePaths and ExcludePaths do not limit authentication,
      which runs for every route that does not skip it (SkipAuthMethods) - an
      authenticator left out of a path would leave the path unauthenticated. }
    function AppliesTo(ARequest: TRALRequest): boolean; override;
    { What a request this scheme already answered (AResult) means to the
      brute-force protection - see TRALServerPlugin.AttemptOf. The base rule:
      credentials of this scheme that were checked count, refused (401) as a
      guess and accepted as proof; the scheme's own routes say nothing. }
    function AttemptOf(ARequest: TRALRequest; AResponse: TRALResponse;
      AResult: TRALAuthResult; AOnOwnRoute: boolean): TRALAuthAttempt; override;
    { the plugin side of the same work }
    /// ppAuthenticate: Validate, read as a verdict
    function Authenticate(ARequest: TRALRequest; AResponse: TRALResponse;
      ARoute: TRALRoute): TRALAuthResult; override;
    /// Answers a request to the token route; the default answers 404.
    procedure BeforeValidate(ARequest: TRALRequest; AResponse: TRALResponse); virtual;
    /// The token route when ARequest is for it, else nil.
    function CanAnswerRoute(ARequest: TRALRequest; AResponse: TRALResponse): TRALRoute;
    { Credentials that did not come in an Authorization header - the JWT
      raltoken cookie. TRALServer.DecodeAuth calls it when the header is absent. }
    procedure DecodeWithoutHeader(ARequest: TRALRequest); virtual;
    { ppProcess: answers the plugin's own route, and 401/403 for a request
      that does not pass. Only the first authenticator of the server asks for
      the verdict: Host.Authenticate already hears all of them. }
    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
    /// ppResolveRoute: the plugin's own route, when it is the one requested
    function ResolveRoute(ARequest: TRALRequest; AResponse: TRALResponse): TRALRoute; override;
    /// Main method of authenticator, all validations must be done here
    procedure Validate(ARequest: TRALRequest; AResponse: TRALResponse); virtual; abstract;

    /// The route of the scheme (token, login), nil when it has none.
    property AuthRoute: TRALBaseRoute read GetAuthRoute write SetAuthRoute;
    /// The scheme.
    property AuthType: TRALAuthTypes read FAuthType;
  end;

{ Whether the identity of ARequest has what ARoute asks: its Roles (any, or all
  with RequireAllRoles) and, when it names a Policy, the PolicyPassed mark the
  authorization plugin leaves. A route that asks nothing is always authorized }
function RALRouteAuthorized(ARequest: TRALRequest; ARoute: TRALBaseRoute): boolean;
{ The roles a claim holds as a list separated by commas: a JSON array of
  strings ('["a","b"]'), a scope ('a b') or a list ('a,b'). A role with a blank
  or a comma in its name does not survive the list: RALAddRolesOfClaim keeps it. }
function RALRolesOfClaim(const AValue: StringRAL): StringRAL;
{ Adds the roles of a claim to AIdentity: each element of a JSON array whole
  ('["IT admin"]' is the role 'IT admin', never 'IT' and 'admin'), nested
  arrays included; any other value is a scope ('a b') or a list ('a,b'),
  split at blanks and commas. }
procedure RALAddRolesOfClaim(AIdentity: TRALIdentity; const AValue: StringRAL);
{ Fills AIdentity from the claims of a token AParams accepted: the name is sub,
  every claim is kept, and the roles come from the claims named in
  ARolesClaims (separated by commas: 'roles,groups,scope') }
procedure RALIdentityFromClaims(AIdentity: TRALIdentity; AParams: TRALJWTParams;
  const ARolesClaims: StringRAL; AScheme: TRALAuthTypes);
{ Adds AChallenge to the WWW-Authenticate of AResponse: several authenticators
  refusing the same request each offer theirs (RFC 9110 11.6.1), in one field
  - the params of a response keep one value per name. }
procedure RALAddChallenge(AResponse: TRALResponse; const AChallenge: StringRAL);
{ AValue as printable ASCII for a challenge's error_description: accented
  Latin-1 letters lose the accent, anything else non-ASCII becomes '?' }
function RALChallengeText(const AValue: StringRAL): StringRAL;

implementation

uses
  RALJson;

{ RFC 6750 only lets error_description carry printable ASCII other than '"' and
  '\', and the text comes from the language files. Works on the UTF-8 bytes, so
  it behaves the same on every compiler: an accented Latin-1 letter (lead byte
  $C3) keeps its base letter, any other non-ASCII character becomes '?' }
function RALChallengeText(const AValue: StringRAL): StringRAL;
const
  cLatin1 = 'AAAAAAACEEEEIIIIDNOOOOOxOUUUUYTsaaaaaaaceeeeiiiidnooooo/ouuuuyty';
var
  vInt, vLast, vCode: integer;
  vChar: AnsiChar;
begin
  Result := '';
  vInt := POSINISTR;
  vLast := RALHighStr(AValue);
  while vInt <= vLast do
  begin
    vCode := Ord(AValue[vInt]);
    Inc(vInt);
    if vCode >= $80 then
    begin
      if (vCode = $C3) and (vInt <= vLast) and (Ord(AValue[vInt]) in [$80..$BF]) then
        vChar := AnsiChar(cLatin1[POSINISTR + Ord(AValue[vInt]) - $80])
      else
        vChar := '?';
      while (vInt <= vLast) and ((Ord(AValue[vInt]) and $C0) = $80) do
        Inc(vInt);
    end
    else if vCode = Ord('"') then
      vChar := ''''
    else if vCode = Ord('\') then
      vChar := '/'
    else if (vCode < $20) or (vCode = $7F) then
      vChar := ' '
    else
      vChar := AnsiChar(vCode);
    Result := Result + StringRAL(vChar);
  end;
end;

function RALRolesOfClaim(const AValue: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
  vChar: AnsiChar;
  vInQuote, vEscape: boolean;
begin
  { one pass: quotes and brackets go, blanks and commas become one comma; a
    comma inside a quoted role is kept out of the separators }
  Result := '';
  vInQuote := False;
  vEscape := False;
  for vInt := POSINISTR to RALHighStr(AValue) do
  begin
    vChar := AValue[vInt];
    if vInQuote then
    begin
      if vEscape then
      begin
        Result := Result + StringRAL(vChar);
        vEscape := False;
      end
      else if vChar = '\' then
        vEscape := True
      else if vChar = '"' then
        vInQuote := False
      else if vChar = ',' then
        Result := Result + ';'
      else
        Result := Result + StringRAL(vChar);
    end
    else if vChar = '"' then
      vInQuote := True
    else if vChar in ['[', ']'] then
      Continue
    else if vChar in [',', ' ', #9, #10, #13] then
    begin
      if (Result <> '') and (Result[RALHighStr(Result)] <> ',') then
        Result := Result + ',';
    end
    else
      Result := Result + StringRAL(vChar);
  end;
  if (Result <> '') and (Result[RALHighStr(Result)] = ',') then
    Delete(Result, RALHighStr(Result), 1);
end;

procedure RALAddRolesOfClaim(AIdentity: TRALIdentity; const AValue: StringRAL);

  procedure AddArray(AArray: TRALJSONArray);
  var
    vInt: IntegerRAL;
    vItem: TRALJSON;
  begin
    for vInt := 0 to AArray.Count - 1 do
    begin
      vItem := AArray.Get(vInt);
      if vItem = nil then
        Continue;
      case vItem.Kind of
        rjkArray:
          AddArray(TRALJSONArray(vItem));
        rjkString, rjkNumber, rjkBoolean:
          AIdentity.AddRole(vItem.AsString);
      end;
    end;
  end;

var
  vText: StringRAL;
  vJson: TRALJSON;
begin
  vText := RALTrim(AValue);
  if (vText = '') or (vText[POSINISTR] <> '[') then
  begin
    AIdentity.AddRoles(AValue);
    Exit;
  end;
  vJson := nil;
  try
    try
      vJson := TRALJSON.ParseJSON(vText);
    except
      vJson := nil;
    end;
    if vJson is TRALJSONArray then
      AddArray(TRALJSONArray(vJson))
    else
      // not a JSON array after all: read as the old list was
      AIdentity.AddRoles(RALRolesOfClaim(AValue));
  finally
    vJson.Free;
  end;
end;

procedure RALIdentityFromClaims(AIdentity: TRALIdentity; AParams: TRALJWTParams;
  const ARolesClaims: StringRAL; AScheme: TRALAuthTypes);
var
  vList: TStringList;
  vInt: IntegerRAL;
  vName: StringRAL;
begin
  AIdentity.Clear;
  AIdentity.AuthScheme := AScheme;
  AIdentity.Name := AParams.Subject;
  if AParams.Subject <> '' then
    AIdentity.SetClaim('sub', AParams.Subject);
  if AParams.Issuer <> '' then
    AIdentity.SetClaim('iss', AParams.Issuer);
  if AParams.Audience <> '' then
    AIdentity.SetClaim('aud', AParams.Audience);
  if AParams.Id <> '' then
    AIdentity.SetClaim('jti', AParams.Id);
  vList := TStringList.Create;
  try
    vList.Text := StringReplace(string(ARolesClaims), ',', sLineBreak, [rfReplaceAll]);
    for vInt := 0 to vList.Count - 1 do
    begin
      vName := StringRAL(Trim(vList[vInt]));
      if vName <> '' then
        RALAddRolesOfClaim(AIdentity, AParams.GetClaim(vName));
    end;
  finally
    vList.Free;
  end;
  AParams.CopyClaimsTo(AIdentity.Claims);
end;

function RALRouteAuthorized(ARequest: TRALRequest; ARoute: TRALBaseRoute): boolean;
var
  vRoles: StringRAL;
  vAll: boolean;
begin
  Result := True;
  if ARoute = nil then
    Exit;
  if ARoute.RequiredRoles(vRoles, vAll) then
    Result := ARequest.HasIdentity and ARequest.Identity.HasRoles(vRoles, vAll);
  if Result and (ARoute.RequiredPolicy <> '') then
    Result := ARequest.HasIdentity and ARequest.Identity.PolicyPassed;
end;

procedure RALAddChallenge(AResponse: TRALResponse; const AChallenge: StringRAL);
var
  vParam: TRALParam;
begin
  vParam := AResponse.Params.GetKind['WWW-Authenticate', rpkHEADER];
  if (vParam <> nil) and (vParam.AsString <> '') then
    vParam.AsString := vParam.AsString + ', ' + AChallenge
  else
    AResponse.AddHeader('WWW-Authenticate', AChallenge);
end;

{ TRALAuthClient }

constructor TRALAuthClient.Create(AOwner: TComponent);
begin
  inherited;
  FAutoGetToken := True;
  FCritAuth := TCriticalSection.Create;
end;

destructor TRALAuthClient.Destroy;
begin
  FreeAndNil(FCritAuth);
  inherited;
end;

procedure TRALAuthClient.Lock;
begin
  FCritAuth.Acquire;
end;

procedure TRALAuthClient.Unlock;
begin
  FCritAuth.Release;
end;

function TRALAuthClient.HandleChallenge(ARequest: TRALRequest;
  AResponse: TRALResponse): boolean;
begin
  { what the client always did with a 401: send once more }
  Result := True;
end;

function TRALAuthClient.IsAuthenticated: boolean;
begin
  Result := False;
end;

function TRALAuthClient.Prepare(ATransport: TRALAuthTransport; AVars: TStringList;
  AResponse: TRALResponse): IntegerRAL;
begin
  Result := 0; // nothing to obtain
end;

{ TRALAuthentication }

constructor TRALAuthentication.Create(AOwner: TComponent);
begin
  inherited;
  FAuthType := ratNone;
end;

procedure TRALAuthentication.SetAuthType(AType: TRALAuthTypes);
begin
  FAuthType := AType;
end;

{ TRALAuthServer }

constructor TRALAuthServer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAuthType := ratNone;
end;

class function TRALAuthServer.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityAuthentication;
end;

function TRALAuthServer.Phases: TRALPluginPhases;
begin
  Result := [ppProcess, ppResolveRoute, ppAuthenticate];
end;

procedure TRALAuthServer.SetAuthType(AType: TRALAuthTypes);
begin
  FAuthType := AType;
end;

procedure TRALAuthServer.BeforeValidate(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  AResponse.Answer(HTTP_NotFound);
end;

function TRALAuthServer.CanAnswerRoute(ARequest: TRALRequest; AResponse: TRALResponse)
  : TRALRoute;
begin
  // Basic has no route of its own: GetAuthRoute is nil there
  Result := TRALRoute(GetAuthRoute);
  if (Result <> nil) and not RALSameName(Result.GetFullRoute, ARequest.Query) then
    Result := nil;
end;

procedure TRALAuthServer.DecodeWithoutHeader(ARequest: TRALRequest);
begin
  // only the schemes that also travel outside the header override this
end;

function TRALAuthServer.ResolveRoute(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALRoute;
begin
  Result := CanAnswerRoute(ARequest, AResponse);
end;

procedure TRALAuthServer.ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
  var AHandled: boolean);
var
  vRoute: TRALRoute;
  vResult: TRALAuthResult;

  { an authenticator that answers refusals in its own form (a SOAP fault) did,
    so the plain 401/403 is not written over it }
  function RefusalAnswered(AResult: TRALAuthResult): boolean;
  var
    vInt: IntegerRAL;
    vPlugin: TRALServerPlugin;
  begin
    Result := False;
    for vInt := 0 to Host.PluginCount - 1 do
    begin
      vPlugin := Host.GetPlugin(vInt);
      if (vPlugin is TRALAuthServer) and vPlugin.Enabled and
         TRALAuthServer(vPlugin).AnswerRefusal(ARequest, AResponse, AResult) then
      begin
        Result := True;
        Exit;
      end;
    end;
  end;

begin
  vRoute := Host.FindRoute(ARequest, AResponse);
  if vRoute = nil then
    Exit;

  { the route this plugin offered is its own to answer: no module has it }
  if ARequest.RouteOwner = Self then
  begin
    if ARequest.Method <> amOPTIONS then
    begin
      BeforeValidate(ARequest, AResponse);
      { a token route checks a secret too - the JWT login, where OnGetToken
        reads the password - and counts, or that one could be tried without
        limit }
      if AResponse.StatusCode < HTTP_BadRequest then
        vResult := arAccepted
      else if AResponse.StatusCode = HTTP_Unauthorized then
        vResult := arUnauthorized
      else
        vResult := arForbidden;
      Host.ReportAttempt(ARequest, AResponse,
        AttemptOf(ARequest, AResponse, vResult, True));
    end;
    AHandled := True;
    Exit;
  end;

  if Host.FindPlugin(TRALAuthServer) <> Self then
    Exit;

  { what the module answers without running the route - the preflight, 405 for
    a method the route does not take - is not authenticated, and neither is a
    method the route skips }
  if (ARequest.Method = amOPTIONS) or (not vRoute.IsMethodAllowed(ARequest.Method)) or
     vRoute.IsMethodSkipped(ARequest.Method) then
    Exit;

  case Host.Authenticate(ARequest, AResponse, vRoute) of
    arAccepted:
    begin
      { one authenticator accepted: what the others that refused left - the
        401 and their challenges - is not the answer }
      if AResponse.StatusCode >= HTTP_BadRequest then
        AResponse.StatusCode := HTTP_OK;
      AResponse.Params.DelParam('WWW-Authenticate', rpkHEADER);
      { who the user is was settled; what the route asks of them is another
        matter: a missing role or a failed policy is 403, never 401 }
      if not RALRouteAuthorized(ARequest, vRoute) then
      begin
        if not RefusalAnswered(arForbidden) then
          AResponse.Answer(HTTP_Forbidden);
        AHandled := True;
      end;
    end;
    arUnauthorized:
    begin
      if not RefusalAnswered(arUnauthorized) then
        AResponse.Answer(HTTP_Unauthorized);
      AHandled := True;
    end;
    arForbidden:
    begin
      { the authenticator's own server error - a JWT with no key says so - is
        not a refusal of the client: it goes out as it is }
      if (AResponse.StatusCode < HTTP_InternalError) and
         not RefusalAnswered(arForbidden) then
        AResponse.Answer(HTTP_Forbidden);
      AHandled := True;
    end;
  end;
end;

function TRALAuthServer.Authenticate(ARequest: TRALRequest; AResponse: TRALResponse;
  ARoute: TRALRoute): TRALAuthResult;
begin
  { Validate answers by the status it leaves: below 400 lets the route run,
    401 asks for credentials, anything else refuses them }
  Validate(ARequest, AResponse);
  if AResponse.StatusCode < HTTP_BadRequest then
    Result := arAccepted
  else if AResponse.StatusCode = HTTP_Unauthorized then
    Result := arUnauthorized
  else
    Result := arForbidden;
end;

function TRALAuthServer.AttemptOf(ARequest: TRALRequest; AResponse: TRALResponse;
  AResult: TRALAuthResult; AOnOwnRoute: boolean): TRALAuthAttempt;
begin
  { credentials of this scheme came and were checked: refused, a guess;
    accepted, proof. 401 only - a 403 is a refusal of someone already known.
    A route of the scheme's own says nothing unless the scheme says so }
  Result := raaNone;
  if AOnOwnRoute or (ARequest.Authorization.AuthType <> AuthType) then
    Exit;
  if AResult = arAccepted then
    Result := raaPassed
  else if AResult = arUnauthorized then
    Result := raaFailed;
end;

function TRALAuthServer.AnswerRefusal(ARequest: TRALRequest; AResponse: TRALResponse;
  AResult: TRALAuthResult): boolean;
begin
  Result := False;
end;

function TRALAuthServer.AppliesTo(ARequest: TRALRequest): boolean;
begin
  { the first authenticator asks for the verdict of all: skipped on a path,
    nobody would ask there }
  Result := True;
end;

function TRALAuthServer.GetAuthRoute: TRALBaseRoute;
begin
  Result := nil;
end;

procedure TRALAuthServer.SetAuthRoute(ARoute: TRALBaseRoute);
begin
  // not implmented
end;

end.
