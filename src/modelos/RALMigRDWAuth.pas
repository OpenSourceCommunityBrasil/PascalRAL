{ RALMigRDWAuth - written by the PascalRAL migrator.

  In REST DataWare the authentication is an option of the server, which a program
  can change while it runs (a combo box, an .ini file). In RAL each kind of
  authentication is a plugin. RDWAuth(Server) keeps the options your code already
  sets, with the names it already uses, and moves them to the RAL plugins:
    - rdwAONone switches every authentication plugin of the server off;
    - rdwAOBasic uses the TRALServerBasicAuth of the server, or creates one;
    - rdwAOBearer and rdwAOToken use the TRALServerJWTAuth of the server, or create
      one. It refuses every request until TokenHash has the key and OnGetToken of
      the plugin says who may log in: the tokens are RAL's own (JWT).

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
  RALServer, RALAuthBase, RALAuthentication;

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

  /// Options of the token authentications.
  TRDWAuthTokenParam = class(TRDWAuthOptionParam)
  private
    FTokenType: TRDWTokenType;
    function GetGetTokenEvent: string;
    function GetLifeCycle: Integer;
    function GetServerSignature: string;
    function GetTokenHash: string;
    procedure SetGetTokenEvent(const AValue: string);
    procedure SetLifeCycle(const AValue: Integer);
    procedure SetServerSignature(const AValue: string);
    procedure SetTokenHash(const AValue: string);
  public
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
    FOption: TRDWAuthOption;
    FTokenParams: TRDWAuthOptionTokenServer;
    function Find(AClass: TComponentClass): TRALAuthServer;
    function FindIn(AOwner: TComponent; AClass: TComponentClass; AEnabled: Boolean): TRALAuthServer;
    function GetHasAuthentication: Boolean;
    function GetOptionParams: TRDWAuthOptionParam;
    function GetPassword: string;
    function GetUserName: string;
    procedure SetAuthorizationOption(const AValue: TRDWAuthOption);
    procedure SetHasAuthentication(const AValue: Boolean);
    procedure SetPassword(const AValue: string);
    procedure SetUserName(const AValue: string);
    procedure SwitchOff(AOwner: TComponent; AKeep: TRALAuthServer);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    /// The Basic plugin of the server, created switched off when there is none.
    function Basic: TRALServerBasicAuth;
    /// The JWT plugin of the server, created switched off when there is none.
    function JWT: TRALServerJWTAuth;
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

implementation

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

function TRDWAuthTokenParam.GetGetTokenEvent: string;
begin
  Result := string(FAuth.JWT.AuthRoute.Route);
end;

function TRDWAuthTokenParam.GetLifeCycle: Integer;
begin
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
  FAuth.JWT.ExpirationSecs := AValue;
end;

procedure TRDWAuthTokenParam.SetServerSignature(const AValue: string);
begin
  FAuth.JWT.Issuer := AValue;
end;

procedure TRDWAuthTokenParam.SetTokenHash(const AValue: string);
begin
  FAuth.JWT.SignSecretKey := AValue;
end;

{ TRALMigRDWAuth }

constructor TRALMigRDWAuth.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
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
    if (vComp is AClass) and (vComp is TRALAuthServer) and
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
       (TRALAuthServer(AOwner.Components[vInt]).Server = Owner) then
      TRALAuthServer(AOwner.Components[vInt]).Enabled := False;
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
