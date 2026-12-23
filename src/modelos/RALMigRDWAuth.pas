{ RALMigRDWAuth - written by the PascalRAL migrator.

  In REST DataWare the authentication is an option of the server, which a program
  can change while it runs (a combo box, an .ini file). In RAL each kind of
  authentication is a plugin. RDWAuth(Server) keeps the options your code already
  sets, with the names it already uses, and moves them to the RAL plugins:
    - rdwAONone switches every authentication plugin of the server off;
    - rdwAOBasic uses the TRALServerBasicAuth of the server, or creates one;
    - rdwAOBearer and rdwAOToken use the TRALServerJWTAuth of the server, or create
      one. The tokens are RAL's own (JWT), and nobody gets one until OnGetToken says
      who may log in.
  RDWLogin links the login events of a data module (OnUserBasicAuth, OnGetToken and
  OnUserTokenAuth) to those plugins: the event decides, on the same data module that
  answers the request. Without TokenHash, or with the one every REST DataWare has by
  default, the key is made when the program starts: a token stops counting when it
  ends. Set TokenHash to keep them, or to share them between servers.

  Code that always uses the same authentication does not need this unit: drop a
  TRALServerBasicAuth or TRALServerJWTAuth on the form and set its Server. }
unit RALMigRDWAuth;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALServer, RALAuthBase, RALAuthentication, RALPlugin, RALRequest, RALResponse, RALToken,
  RALTypes, RALMigRDW;

const
  /// The message REST DataWare refuses a login with.
  cRDWInvalidAuth = 'HTTP/1.1 401 Unauthorized';

type
  TRDWAuthOption = (rdwAONone, rdwAOBasic, rdwAOBearer, rdwAOToken, rdwOAuth);
  TRDWTokenType = (rdwTS, rdwJWT, rdwPersonal);

  TRALMigRDWAuth = class;

  /// Options of the authentication in use.
  TRDWAuthOptionParam = class(TPersistent)
  private
    FAuth: TRALMigRDWAuth;
  public
    constructor Create(AAuth: TRALMigRDWAuth);
  end;

  /// User and password of the Basic authentication.
  TRDWAuthOptionBasic = class(TRDWAuthOptionParam)
  private
    function GetAuthDialog: Boolean;
    function GetPassword: string;
    function GetUsername: string;
    procedure SetAuthDialog(const AValue: Boolean);
    procedure SetPassword(const AValue: string);
    procedure SetUsername(const AValue: string);
  public
    property AuthDialog: Boolean read GetAuthDialog write SetAuthDialog;
    property Password: string read GetPassword write SetPassword;
    property Username: string read GetUsername write SetUsername;
  end;

  { Options of the token authentications. The login events get one of their own, as
    AuthOptions: what they change counts for that request }
  TRDWAuthTokenParam = class(TRDWAuthOptionParam)
  private
    FBeginTime: TDateTime;
    /// The claims GetToken signed, and the token it made.
    FClaims: string;
    FEndTime: TDateTime;
    FKey: string;
    FLifeCycle: Integer;
    /// The options of one request.
    FOfRequest: Boolean;
    FSecrets: string;
    FToken: string;
    FTokenType: TRDWTokenType;
    function GetGetTokenEvent: string;
    procedure ReadClaims(AClaims: TRALJWTParams);
    function GetLifeCycle: Integer;
    function GetServerSignature: string;
    function GetTokenHash: string;
    procedure SetGetTokenEvent(const AValue: string);
    procedure SetLifeCycle(const AValue: Integer);
    procedure SetServerSignature(const AValue: string);
    procedure SetTokenHash(const AValue: string);
  public
    { Reads AToken into Secrets, BeginTime and EndTime; False when this server did not
      make it or it expired }
    function FromToken(const AToken: string): Boolean;
    /// A new token that carries ASecrets.
    function GetToken(const ASecrets: string): string;
    /// When the token was made.
    property BeginTime: TDateTime read FBeginTime write FBeginTime;
    /// When the token expires; 0 when it does not.
    property EndTime: TDateTime read FEndTime write FEndTime;
    /// Kept for the code that reads it: the token comes in the Authorization header.
    property Key: string read FKey write FKey;
    /// What GetToken put in the token. FromToken and OnUserTokenAuth give it as RDW does,
    /// a JSON with the text in base64 (secrets) and its md5.
    property Secrets: string read FSecrets write FSecrets;
    /// Route that gives the tokens.
    property GetTokenEvent: string read GetGetTokenEvent write SetGetTokenEvent;
    /// Seconds a token is valid.
    property LifeCycle: Integer read GetLifeCycle write SetLifeCycle;
    /// Who issues the tokens.
    property ServerSignature: string read GetServerSignature write SetServerSignature;
    /// Key the tokens are signed with.
    property TokenHash: string read GetTokenHash write SetTokenHash;
    /// Kept for the code that reads it: the tokens are always JWT.
    property TokenType: TRDWTokenType read FTokenType write FTokenType;
  end;

  TRDWAuthOptionBearerServer = class(TRDWAuthTokenParam);
  TRDWAuthOptionTokenServer = class(TRDWAuthTokenParam);
  /// AuthOptions of the token events.
  TRALMigRDWToken = TRDWAuthTokenParam;

  /// OnUserBasicAuth: decides the user and password of a request.
  TRALMigRDWUserBasicAuth = procedure(Welcomemsg, AccessTag, Username, Password: string;
    ARequest: TRALRequest; AResponse: TRALResponse; var ErrorCode: Integer;
    var ErrorMessage: string; var Accept: Boolean) of object;
  { OnGetToken gives a token (TokenID) to who may log in; OnUserTokenAuth decides a
    request that came with a good one }
  TRALMigRDWUserToken = procedure(Welcomemsg, AccessTag: string; ARequest: TRALRequest;
    AResponse: TRALResponse; AuthOptions: TRALMigRDWToken; var ErrorCode: Integer;
    var ErrorMessage: string; var TokenID: string; var Accept: Boolean) of object;

  /// The login events of a data module class: names of its published methods.
  TRALMigRDWLogin = class(TCollectionItem)
  public
    GetToken: string;
    ModuleClass: TComponentClass;
    UserBasicAuth: string;
    UserTokenAuth: string;
  end;

  TRESTDWAuthOption = TRDWAuthOption;
  TRESTDWTokenType = TRDWTokenType;
  TRESTDWAuthOptionBasic = TRDWAuthOptionBasic;
  TRESTDWAuthOptionBearerServer = TRDWAuthOptionBearerServer;
  TRESTDWAuthOptionTokenServer = TRDWAuthOptionTokenServer;

  /// The authentication options of one server.
  TRALMigRDWAuth = class(TComponent)
  private
    FBasicParams: TRDWAuthOptionBasic;
    FBearerParams: TRDWAuthOptionBearerServer;
    /// What the code chose in Authenticator, or the copy of it for this server.
    FChosen: TRALAuthServer;
    /// Seconds of a token, taken from the plugin: the login signs the expiration itself.
    FLifeCycle: Integer;
    FLogins: TCollection;
    FRefusal: TRALAuthServer;
    FOption: TRDWAuthOption;
    FTokenParams: TRDWAuthOptionTokenServer;
    procedure DoGetToken(ARequest: TRALRequest; AResponse: TRALResponse;
      AParams: TRALJWTParams; var AResult: Boolean);
    procedure DoRenewToken(ARequest: TRALRequest; AResponse: TRALResponse;
      AParams: TRALJWTParams; var AResult: Boolean);
    procedure DoUserBasic(ARequest: TRALRequest; AResponse: TRALResponse; var AResult: Boolean);
    procedure DoUserToken(ARequest: TRALRequest; AResponse: TRALResponse;
      AParams: TRALJWTParams; var AResult: Boolean);
    function Find(AClass: TComponentClass): TRALAuthServer;
    function FindIn(AOwner: TComponent; AClass: TComponentClass; AEnabled: Boolean): TRALAuthServer;
    function GetAuthenticator: TRALAuthServer;
    function GetHasAuthentication: Boolean;
    function GetOptionParams: TRDWAuthOptionParam;
    function GetPassword: string;
    function GetUserName: string;
    /// The login events of APlugin become the ones of the data modules.
    procedure Hook(APlugin: TRALAuthServer);
    /// The events of the data module that answers ARequest, or nil.
    function LoginOf(ARequest: TRALRequest): TRALMigRDWLogin;
    procedure Refuse(AResponse: TRALResponse; ACode: Integer; const AMessage: string);
    procedure SetAuthenticator(AValue: TRALAuthServer);
    procedure SetAuthorizationOption(const AValue: TRDWAuthOption);
    procedure SetHasAuthentication(const AValue: Boolean);
    procedure SetPassword(const AValue: string);
    procedure SetUserName(const AValue: string);
    procedure SwitchOff(AOwner: TComponent; AKeep: TRALAuthServer);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    /// The Basic plugin of the server, created switched off when there is none.
    function Basic: TRALServerBasicAuth;
    /// The JWT plugin of the server, created switched off when there is none.
    function JWT: TRALServerJWTAuth;
    { The authentication component of the server (RDW 2.1); nil switches it off. A RAL
      plugin serves one server: when AValue is already in another one, this server
      gets a plugin of its own with the same user and password, or the same key. }
    property Authenticator: TRALAuthServer read GetAuthenticator write SetAuthenticator;
    property AuthorizationOption: TRDWAuthOption read FOption write SetAuthorizationOption;
    /// Options of AuthorizationOption; nil for rdwAONone.
    property OptionParams: TRDWAuthOptionParam read GetOptionParams;
    /// ServerParams of the older versions: Basic on or off.
    property HasAuthentication: Boolean read GetHasAuthentication write SetHasAuthentication;
    property Password: string read GetPassword write SetPassword;
    property UserName: string read GetUserName write SetUserName;
  end;

/// The authentication options of AServer.
function RDWAuth(AServer: TRALServer): TRALMigRDWAuth;

{ The login events of the data module class AClass decide who enters AServer: names of
  published methods, '' for an event it does not have }
procedure RDWLogin(AServer: TRALServer; AClass: TComponentClass; const AUserBasicAuth,
  AGetToken, AUserTokenAuth: string);

{ The text of a base64 value; one that is not base64 comes back as it is, because part of
  what RDW sent in base64 already comes decoded }
function RDWDecode(const AValue: string): string;

implementation

uses
  DateUtils, RALBase64, RALConsts, RALJson, RALHashBase, RALMD5, RALParams, RALTools;

const
  /// The key every REST DataWare server has when nobody chooses one.
  CKnownKey = 'RDWTS_HASH0011';
  cRefusal = 'text/plain';

function RDWAuth(AServer: TRALServer): TRALMigRDWAuth;
var
  vInt: Integer;
begin
  for vInt := 0 to AServer.ComponentCount - 1 do
    if AServer.Components[vInt] is TRALMigRDWAuth then
    begin
      Result := TRALMigRDWAuth(AServer.Components[vInt]);
      Exit;
    end;
  Result := TRALMigRDWAuth.Create(AServer);
end;

type
  { Keeps the text the login event refused with: the server would put its own page over
    it. It decides nothing, so it acts in no phase }
  TRALMigRDWRefusal = class(TRALAuthServer)
  protected
    function Phases: TRALPluginPhases; override;
  public
    function AnswerRefusal(ARequest: TRALRequest; AResponse: TRALResponse;
      AResult: TRALAuthResult): boolean; override;
    procedure Validate(ARequest: TRALRequest; AResponse: TRALResponse); override;
  end;

function TRALMigRDWRefusal.Phases: TRALPluginPhases;
begin
  Result := [];
end;

function TRALMigRDWRefusal.AnswerRefusal(ARequest: TRALRequest; AResponse: TRALResponse;
  AResult: TRALAuthResult): boolean;
begin
  // Refuse writes text, and the refusals of RAL do not
  Result := (AResponse.StatusCode >= 400) and (Pos(cRefusal, string(AResponse.ContentType)) = 1);
end;

procedure TRALMigRDWRefusal.Validate(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  AResponse.Answer(401);
end;

procedure RDWLogin(AServer: TRALServer; AClass: TComponentClass; const AUserBasicAuth,
  AGetToken, AUserTokenAuth: string);
var
  vAuth: TRALMigRDWAuth;
  vInt: Integer;
  vLogin: TRALMigRDWLogin;
begin
  vAuth := RDWAuth(AServer);
  for vInt := 0 to vAuth.FLogins.Count - 1 do
    if TRALMigRDWLogin(vAuth.FLogins.Items[vInt]).ModuleClass = AClass then
      Exit;
  vLogin := TRALMigRDWLogin(vAuth.FLogins.Add);
  vLogin.ModuleClass := AClass;
  vLogin.UserBasicAuth := AUserBasicAuth;
  vLogin.GetToken := AGetToken;
  vLogin.UserTokenAuth := AUserTokenAuth;
  vAuth.Hook(vAuth.Find(TRALServerBasicAuth));
  vAuth.Hook(vAuth.Find(TRALServerJWTAuth));
end;

function RDWDecode(const AValue: string): string;
var
  vInt, vPads: Integer;
begin
  Result := AValue;
  vPads := 0;
  if (AValue = '') or (Length(AValue) mod 4 <> 0) then
    Exit;
  for vInt := 1 to Length(AValue) do
    case AValue[vInt] of
      'A'..'Z', 'a'..'z', '0'..'9', '+', '/':
        if vPads > 0 then
          Exit;
      '=':
        Inc(vPads);
    else
      Exit;
    end;
  if vPads < 3 then
    Result := string(TRALBase64.DecodeText(StringRAL(AValue)));
end;

function MD5Of(const AValue: StringRAL): StringRAL;
var
  vHash: TRALMD5;
begin
  vHash := TRALMD5.Create;
  try
    vHash.OutputType := rhotHex;
    Result := vHash.HashAsString(AValue);
  finally
    vHash.Free;
  end;
end;

{ TRDWAuthOptionParam }

constructor TRDWAuthOptionParam.Create(AAuth: TRALMigRDWAuth);
begin
  inherited Create;
  FAuth := AAuth;
end;

{ TRDWAuthOptionBasic }

function TRDWAuthOptionBasic.GetAuthDialog: Boolean;
begin
  Result := FAuth.Basic.AuthDialog;
end;

function TRDWAuthOptionBasic.GetPassword: string;
begin
  Result := string(FAuth.Basic.Password);
end;

function TRDWAuthOptionBasic.GetUsername: string;
begin
  Result := string(FAuth.Basic.UserName);
end;

procedure TRDWAuthOptionBasic.SetAuthDialog(const AValue: Boolean);
begin
  FAuth.Basic.AuthDialog := AValue;
end;

procedure TRDWAuthOptionBasic.SetPassword(const AValue: string);
begin
  FAuth.Basic.Password := AValue;
end;

procedure TRDWAuthOptionBasic.SetUsername(const AValue: string);
begin
  FAuth.Basic.UserName := AValue;
end;

{ TRDWAuthTokenParam }

function TRDWAuthTokenParam.GetToken(const ASecrets: string): string;
var
  vClaims: TRALJWTParams;
  vText: StringRAL;
begin
  vClaims := TRALJWTParams.Create;
  try
    // base64, as in RDW: the text may be a JSON of its own
    vClaims.AddClaim('secrets', TRALBase64.Encode(StringRAL(ASecrets)));
    vClaims.AddClaim('md5', MD5Of(StringRAL(ASecrets)));
    vClaims.IssuedAt := Now;
    if LifeCycle > 0 then
      vClaims.Expiration := IncSecond(Now, LifeCycle);
    vText := vClaims.AsJSON;
    FToken := string(FAuth.JWT.GetToken(vText));
    FClaims := string(vText);
    FSecrets := ASecrets;
  finally
    vClaims.Free;
  end;
  Result := FToken;
end;

function TRDWAuthTokenParam.FromToken(const AToken: string): Boolean;
var
  vJWT: TRALJWT;
begin
  vJWT := TRALJWT.Create;
  try
    vJWT.Header.Algorithm := FAuth.JWT.Algorithm;
    vJWT.SignSecretKey := FAuth.JWT.SignSecretKey;
    Result := (FAuth.JWT.SignSecretKey <> '') and vJWT.IsValidToken(StringRAL(AToken));
    if Result then
      ReadClaims(vJWT.Payload);
  finally
    vJWT.Free;
  end;
end;

procedure TRDWAuthTokenParam.ReadClaims(AClaims: TRALJWTParams);
begin
  FSecrets := '{"secrets":"' + string(AClaims.GetClaim('secrets')) + '", "md5":"' +
    string(AClaims.GetClaim('md5')) + '"}';
  FBeginTime := AClaims.IssuedAt;
  FEndTime := AClaims.Expiration;
end;

function TRDWAuthTokenParam.GetGetTokenEvent: string;
begin
  Result := string(FAuth.JWT.AuthRoute.Route);
end;

function TRDWAuthTokenParam.GetLifeCycle: Integer;
begin
  if FOfRequest then
    Result := FLifeCycle
  else if FAuth.FLifeCycle >= 0 then
    Result := FAuth.FLifeCycle
  else
    Result := FAuth.JWT.ExpirationSecs;
end;

function TRDWAuthTokenParam.GetServerSignature: string;
begin
  Result := string(FAuth.JWT.Issuer);
end;

function TRDWAuthTokenParam.GetTokenHash: string;
begin
  Result := string(FAuth.JWT.SignSecretKey);
end;

procedure TRDWAuthTokenParam.SetGetTokenEvent(const AValue: string);
begin
  if AValue <> '' then
    FAuth.JWT.AuthRoute.Route := AValue;
end;

procedure TRDWAuthTokenParam.SetLifeCycle(const AValue: Integer);
begin
  if FOfRequest then
    FLifeCycle := AValue
  else if FAuth.FLifeCycle >= 0 then
    FAuth.FLifeCycle := AValue
  else
    FAuth.JWT.ExpirationSecs := AValue;
end;

procedure TRDWAuthTokenParam.SetServerSignature(const AValue: string);
begin
  FAuth.JWT.Issuer := AValue;
end;

procedure TRDWAuthTokenParam.SetTokenHash(const AValue: string);
begin
  // the key everybody knows signs nothing
  if AValue <> CKnownKey then
    FAuth.JWT.SignSecretKey := AValue;
end;

{ TRALMigRDWAuth }

constructor TRALMigRDWAuth.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLifeCycle := -1;
  FLogins := TCollection.Create(TRALMigRDWLogin);
  FBasicParams := TRDWAuthOptionBasic.Create(Self);
  FBearerParams := TRDWAuthOptionBearerServer.Create(Self);
  FTokenParams := TRDWAuthOptionTokenServer.Create(Self);
  // what the form already has
  if (AOwner.Owner <> nil) and (FindIn(AOwner.Owner, TRALServerBasicAuth, True) <> nil) then
    FOption := rdwAOBasic
  else if (AOwner.Owner <> nil) and (FindIn(AOwner.Owner, TRALServerJWTAuth, True) <> nil) then
    FOption := rdwAOBearer
  else
    FOption := rdwAONone;
end;

destructor TRALMigRDWAuth.Destroy;
begin
  FBasicParams.Free;
  FBearerParams.Free;
  FTokenParams.Free;
  inherited Destroy;
  // after the plugins it owns
  FLogins.Free;
end;

procedure TRALMigRDWAuth.Hook(APlugin: TRALAuthServer);
var
  vInt: Integer;
  vBasic, vToken: Boolean;
  vKey: TRALJWTParams;
  vJWT: TRALServerJWTAuth;
begin
  // whoever knows the default key could sign a token: without another, nobody enters
  if (APlugin is TRALServerJWTAuth) and (TRALServerJWTAuth(APlugin).SignSecretKey = CKnownKey) then
    TRALServerJWTAuth(APlugin).SignSecretKey := '';
  if (APlugin = nil) or (FLogins.Count = 0) then
    Exit;
  if FRefusal = nil then
  begin
    FRefusal := TRALMigRDWRefusal.Create(Self);
    FRefusal.Priority := Low(Smallint);
    FRefusal.Server := TRALServer(Owner);
  end;
  vBasic := False;
  vToken := False;
  for vInt := 0 to FLogins.Count - 1 do
    with TRALMigRDWLogin(FLogins.Items[vInt]) do
    begin
      vBasic := vBasic or (UserBasicAuth <> '');
      vToken := vToken or (GetToken <> '') or (UserTokenAuth <> '');
    end;
  if (APlugin is TRALServerBasicAuth) and vBasic then
    TRALServerBasicAuth(APlugin).OnValidate := DoUserBasic
  else if (APlugin is TRALServerJWTAuth) and vToken then
  begin
    vJWT := TRALServerJWTAuth(APlugin);
    vJWT.OnGetToken := DoGetToken;
    vJWT.OnRenewToken := DoRenewToken;
    vJWT.OnValidate := DoUserToken;
    // RDW gives the token on a GET too
    vJWT.AuthRoute.AllowedMethods := [amGET, amPOST, amOPTIONS];
    { the token of the answer has to be the one the event got from GetToken, which it may
      have kept: it is signed again with the same claims, the expiration among them }
    if vJWT.ExpirationSecs > 0 then
    begin
      FLifeCycle := vJWT.ExpirationSecs;
      vJWT.ExpirationSecs := 0;
    end
    else if FLifeCycle < 0 then
      FLifeCycle := 0;
    if vJWT.SignSecretKey = '' then
    begin
      vKey := TRALJWTParams.Create;
      try
        vJWT.SignSecretKey := '';
        for vInt := 1 to 3 do
        begin
          vKey.createNewId;
          vJWT.SignSecretKey := vJWT.SignSecretKey + vKey.Id;
        end;
      finally
        vKey.Free;
      end;
    end;
  end;
end;

function TRALMigRDWAuth.LoginOf(ARequest: TRALRequest): TRALMigRDWLogin;
var
  vInt: Integer;
begin
  Result := nil;
  if FLogins.Count = 0 then
    Exit;
  // what no event answers (a remote dataset, a file) is of the first data module
  if not (ARequest.RouteOwner is TRALMigRDWRoutes) then
  begin
    Result := TRALMigRDWLogin(FLogins.Items[0]);
    Exit;
  end;
  for vInt := 0 to FLogins.Count - 1 do
    if TRALMigRDWLogin(FLogins.Items[vInt]).ModuleClass =
       TRALMigRDWRoutes(ARequest.RouteOwner).ModuleClass then
    begin
      Result := TRALMigRDWLogin(FLogins.Items[vInt]);
      Exit;
    end;
end;

procedure TRALMigRDWAuth.Refuse(AResponse: TRALResponse; ACode: Integer; const AMessage: string);
begin
  if ACode < 400 then
    ACode := 401;
  if (Trim(AMessage) = '') or (AMessage = cRDWInvalidAuth) then
    AResponse.Answer(ACode)
  else
    AResponse.Answer(ACode, StringRAL(AMessage), cRefusal);
end;

function MethodOf(AModule: TComponent; const AName: string): TMethod;
begin
  Result.Data := AModule;
  Result.Code := AModule.MethodAddress(AName);
  if Result.Code = nil then
    raise Exception.CreateFmt('RALMigRDWAuth: %s has no published method %s',
      [AModule.ClassName, AName]);
end;

procedure TRALMigRDWAuth.DoUserBasic(ARequest: TRALRequest; AResponse: TRALResponse;
  var AResult: Boolean);
var
  vBasic: TRALAuthBasic;
  vCode: Integer;
  vLogin: TRALMigRDWLogin;
  vMessage: string;
  vMethod: TMethod;
  vPlugin: TRALServerBasicAuth;
begin
  AResult := False;
  vBasic := ARequest.Authorization.AsAuthBasic;
  if vBasic = nil then
    Exit;
  vLogin := LoginOf(ARequest);
  if (vLogin = nil) or (vLogin.UserBasicAuth = '') then
  begin
    // a data module without the event: the user and password of the server
    vPlugin := Basic;
    AResult := (vPlugin.UserName <> '') and (vPlugin.Password <> '') and
      RALSameSecret(vBasic.UserName, vPlugin.UserName) and
      RALSameSecret(vBasic.Password, vPlugin.Password);
    Exit;
  end;
  vCode := 401;
  vMessage := cRDWInvalidAuth;
  vMethod := MethodOf(RALMigRDWModule(ARequest, vLogin.ModuleClass), vLogin.UserBasicAuth);
  TRALMigRDWUserBasicAuth(vMethod)('', '', string(vBasic.UserName), string(vBasic.Password),
    ARequest, AResponse, vCode, vMessage, AResult);
  if not AResult then
    Refuse(AResponse, vCode, vMessage);
end;

{ A login may come as a JSON object, the way TRALClientJWTAuth.Payload sends it: its
  members are read as params }
procedure ReadLogin(ARequest: TRALRequest);
var
  vInt: Integer;
  vJson: TRALJSONValue;
  vObject: TRALJSONObject;
begin
  if Copy(TrimLeft(string(ARequest.RequestText)), 1, 1) <> '{' then
    Exit;
  try
    vJson := TRALJSON.ParseJSON(ARequest.RequestText);
  except
    vJson := nil;
  end;
  try
    if vJson is TRALJSONObject then
    begin
      vObject := TRALJSONObject(vJson);
      for vInt := 0 to vObject.Count - 1 do
        if ARequest.Params.Get[vObject.Names[vInt]] = nil then
          ARequest.Params.AddParam(vObject.Names[vInt], vObject.Get(vInt).AsString, rpkFIELD);
    end;
  finally
    vJson.Free;
  end;
end;

procedure TRALMigRDWAuth.DoGetToken(ARequest: TRALRequest; AResponse: TRALResponse;
  AParams: TRALJWTParams; var AResult: Boolean);
var
  vCode, vInt: Integer;
  vLogin: TRALMigRDWLogin;
  vMessage, vToken: string;
  vMethod: TMethod;
  vOptions: TRALMigRDWToken;
begin
  AResult := False;
  vLogin := nil;
  for vInt := FLogins.Count - 1 downto 0 do
    if TRALMigRDWLogin(FLogins.Items[vInt]).GetToken <> '' then
      vLogin := TRALMigRDWLogin(FLogins.Items[vInt]);
  if vLogin = nil then
    Exit;
  ReadLogin(ARequest);
  vCode := 401;
  vMessage := cRDWInvalidAuth;
  vToken := '';
  // the whole header, as the events of RDW take it apart
  if ARequest.Authorization.AuthType = ratBearer then
    vToken := 'Bearer ' + string(ARequest.Authorization.AuthString)
  else if ARequest.Authorization.AuthType = ratBasic then
    vToken := 'Basic ' + string(ARequest.Authorization.AuthString);
  vOptions := TRALMigRDWToken.Create(Self);
  try
    vOptions.FLifeCycle := FTokenParams.LifeCycle;
    vOptions.FOfRequest := True;
    vMethod := MethodOf(RALMigRDWModule(ARequest, vLogin.ModuleClass), vLogin.GetToken);
    TRALMigRDWUserToken(vMethod)('', '', ARequest, AResponse, vOptions, vCode, vMessage,
      vToken, AResult);
    if not AResult then
      Refuse(AResponse, vCode, vMessage)
    else
    begin
      // a token the event made by itself travels inside the one of RAL
      if (vOptions.FToken = '') or (vOptions.FToken <> vToken) then
        vOptions.GetToken(vToken);
      AParams.AsJSON := StringRAL(vOptions.FClaims);
    end;
  finally
    vOptions.Free;
  end;
end;

procedure TRALMigRDWAuth.DoRenewToken(ARequest: TRALRequest; AResponse: TRALResponse;
  AParams: TRALJWTParams; var AResult: Boolean);
begin
  if FTokenParams.LifeCycle > 0 then
    AParams.Expiration := IncSecond(Now, FTokenParams.LifeCycle);
  AResult := True;
end;

procedure TRALMigRDWAuth.DoUserToken(ARequest: TRALRequest; AResponse: TRALResponse;
  AParams: TRALJWTParams; var AResult: Boolean);
var
  vCode: Integer;
  vLogin: TRALMigRDWLogin;
  vMessage, vToken: string;
  vMethod: TMethod;
  vOptions: TRALMigRDWToken;
begin
  // the plugin already checked the signature and the dates
  vLogin := LoginOf(ARequest);
  if (vLogin = nil) or (vLogin.UserTokenAuth = '') then
    Exit;
  AResult := False;
  vCode := 401;
  vMessage := cRDWInvalidAuth;
  vToken := string(ARequest.Authorization.AuthString);
  vOptions := TRALMigRDWToken.Create(Self);
  try
    vOptions.FLifeCycle := FTokenParams.LifeCycle;
    vOptions.FOfRequest := True;
    vOptions.ReadClaims(AParams);
    vMethod := MethodOf(RALMigRDWModule(ARequest, vLogin.ModuleClass), vLogin.UserTokenAuth);
    TRALMigRDWUserToken(vMethod)('', '', ARequest, AResponse, vOptions, vCode, vMessage,
      vToken, AResult);
    if not AResult then
      Refuse(AResponse, vCode, vMessage);
  finally
    vOptions.Free;
  end;
end;

function TRALMigRDWAuth.FindIn(AOwner: TComponent; AClass: TComponentClass;
  AEnabled: Boolean): TRALAuthServer;
var
  vInt: Integer;
  vComp: TComponent;
begin
  Result := nil;
  if AOwner = nil then
    Exit;
  for vInt := 0 to AOwner.ComponentCount - 1 do
  begin
    vComp := AOwner.Components[vInt];
    if (vComp is AClass) and (vComp is TRALAuthServer) and (vComp <> FRefusal) and
       (TRALAuthServer(vComp).Server = Owner) and
       (TRALAuthServer(vComp).Enabled or not AEnabled) then
    begin
      Result := TRALAuthServer(vComp);
      Exit;
    end;
  end;
end;

function TRALMigRDWAuth.Find(AClass: TComponentClass): TRALAuthServer;
begin
  Result := FindIn(Owner.Owner, AClass, False);
  if Result = nil then
    Result := FindIn(Self, AClass, False);
end;

function TRALMigRDWAuth.Basic: TRALServerBasicAuth;
begin
  Result := TRALServerBasicAuth(Find(TRALServerBasicAuth));
  if Result = nil then
  begin
    Result := TRALServerBasicAuth.Create(Self);
    Result.Enabled := False;
    Hook(Result);
    Result.Server := TRALServer(Owner);
  end;
end;

function TRALMigRDWAuth.JWT: TRALServerJWTAuth;
begin
  Result := TRALServerJWTAuth(Find(TRALServerJWTAuth));
  if Result = nil then
  begin
    Result := TRALServerJWTAuth.Create(Self);
    Result.Enabled := False;
    Hook(Result);
    Result.Server := TRALServer(Owner);
  end;
end;

procedure TRALMigRDWAuth.SwitchOff(AOwner: TComponent; AKeep: TRALAuthServer);
var
  vInt: Integer;
begin
  if AOwner = nil then
    Exit;
  for vInt := 0 to AOwner.ComponentCount - 1 do
    if (AOwner.Components[vInt] is TRALAuthServer) and (AOwner.Components[vInt] <> AKeep) and
       (AOwner.Components[vInt] <> FRefusal) and
       (TRALAuthServer(AOwner.Components[vInt]).Server = Owner) then
      TRALAuthServer(AOwner.Components[vInt]).Enabled := False;
end;

procedure TRALMigRDWAuth.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FChosen) then
    FChosen := nil;
end;

function TRALMigRDWAuth.GetAuthenticator: TRALAuthServer;
begin
  if (FChosen <> nil) and FChosen.Enabled then
    Result := FChosen
  else
    Result := FindIn(Owner.Owner, TRALAuthServer, True);
  if Result = nil then
    Result := FindIn(Self, TRALAuthServer, True);
end;

procedure TRALMigRDWAuth.SetAuthenticator(AValue: TRALAuthServer);
var
  vPlugin: TRALAuthServer;
begin
  vPlugin := AValue;
  if (AValue <> nil) and (AValue.Server <> nil) and (AValue.Server <> Owner) then
  begin
    if AValue is TRALServerBasicAuth then
    begin
      vPlugin := Basic;
      TRALServerBasicAuth(vPlugin).AuthDialog := TRALServerBasicAuth(AValue).AuthDialog;
      TRALServerBasicAuth(vPlugin).UserName := TRALServerBasicAuth(AValue).UserName;
      TRALServerBasicAuth(vPlugin).Password := TRALServerBasicAuth(AValue).Password;
    end
    else
    begin
      // without a key it refuses every request
      vPlugin := JWT;
      if AValue is TRALServerJWTAuth then
      begin
        TRALServerJWTAuth(vPlugin).SignSecretKey := TRALServerJWTAuth(AValue).SignSecretKey;
        // it may be in the options of the other server already
        TRALServerJWTAuth(vPlugin).ExpirationSecs :=
          TRDWAuthTokenParam(RDWAuth(TRALServer(AValue.Server)).FTokenParams).LifeCycle;
        TRALServerJWTAuth(vPlugin).Issuer := TRALServerJWTAuth(AValue).Issuer;
        TRALServerJWTAuth(vPlugin).OnGetToken := TRALServerJWTAuth(AValue).OnGetToken;
        TRALServerJWTAuth(vPlugin).OnValidate := TRALServerJWTAuth(AValue).OnValidate;
      end;
    end;
  end;
  // the new one goes on before the others go off: the server may be running
  if vPlugin <> nil then
  begin
    Hook(vPlugin);
    vPlugin.Enabled := True;
    vPlugin.Server := TRALServer(Owner);
  end;
  SwitchOff(Owner.Owner, vPlugin);
  SwitchOff(Self, vPlugin);
  if (FChosen <> nil) and (FChosen <> vPlugin) and (FChosen.Server = Owner) then
    FChosen.Enabled := False;
  FChosen := vPlugin;
  if vPlugin = nil then
    FOption := rdwAONone
  else
  begin
    vPlugin.FreeNotification(Self);
    if vPlugin is TRALServerBasicAuth then
      FOption := rdwAOBasic
    else
      FOption := rdwAOToken;
  end;
end;

procedure TRALMigRDWAuth.SetAuthorizationOption(const AValue: TRDWAuthOption);
var
  vPlugin: TRALAuthServer;
begin
  vPlugin := nil;
  case AValue of
    rdwAONone: ;
    rdwAOBasic: vPlugin := Basic;
  else
    vPlugin := JWT;
  end;
  // the new one goes on before the others go off: the server may be running
  if vPlugin <> nil then
    vPlugin.Enabled := True;
  SwitchOff(Owner.Owner, vPlugin);
  SwitchOff(Self, vPlugin);
  if (FChosen <> nil) and (FChosen <> vPlugin) and (FChosen.Server = Owner) then
    FChosen.Enabled := False;
  FOption := AValue;
end;

function TRALMigRDWAuth.GetOptionParams: TRDWAuthOptionParam;
begin
  case FOption of
    rdwAONone: Result := nil;
    rdwAOBasic: Result := FBasicParams;
    rdwAOToken: Result := FTokenParams;
  else
    Result := FBearerParams;
  end;
end;

function TRALMigRDWAuth.GetHasAuthentication: Boolean;
begin
  Result := FOption <> rdwAONone;
end;

function TRALMigRDWAuth.GetPassword: string;
begin
  Result := FBasicParams.Password;
end;

function TRALMigRDWAuth.GetUserName: string;
begin
  Result := FBasicParams.Username;
end;

procedure TRALMigRDWAuth.SetHasAuthentication(const AValue: Boolean);
begin
  if AValue then
    AuthorizationOption := rdwAOBasic
  else
    AuthorizationOption := rdwAONone;
end;

procedure TRALMigRDWAuth.SetPassword(const AValue: string);
begin
  FBasicParams.Password := AValue;
end;

procedure TRALMigRDWAuth.SetUserName(const AValue: string);
begin
  FBasicParams.Username := AValue;
end;

end.
