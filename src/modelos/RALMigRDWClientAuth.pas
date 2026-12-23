{ RALMigRDWClientAuth - written by the PascalRAL migrator.
  The token login of the REST DataWare clients, on the RAL client:

    RDWUseToken(Client) makes TRALClientJWTAuth the authentication of Client: the
      component of the form named after it ('RALClient1Token'), or a new one that asks
      the route GetToken. RAL asks for the token by itself, before the first request and
      again when the server refuses the one it has; OnBeforeGetToken fills the login.
    BeginTime, EndTime, Secrets and the other options of RDW are members of
      TRALClientJWTAuth here.

  The file is yours: nothing in RAL depends on it. }
unit RALMigRDWClientAuth;

{$IFDEF FPC}
  {$mode Delphi}{$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALAuthentication, RALClient, RALTypes;

type
  /// Kept for the code that uses the types; the RAL token is always a JWT.
  TRDWTokenType = (rdwTS, rdwJWT, rdwPersonal);
  { Where RDW sent the token. RAL sends it in the Authorization header, which the
    server reads whatever this says }
  TRDWTokenRequest = (rdwtHeader, rdwtRequest);
  TRESTDWTokenType = TRDWTokenType;
  TRESTDWTokenRequest = TRDWTokenRequest;

  TRALMigRDWTokenHelper = class helper for TRALClientJWTAuth
  private
    function GetBeginTime: TDateTime;
    function GetEndTime: TDateTime;
    function GetGetTokenEvent: string;
    function GetKey: string;
    function GetSecrets: string;
    function GetTokenRequestType: TRDWTokenRequest;
    function GetTokenType: TRDWTokenType;
    function GetTrue: Boolean;
    procedure SetGetTokenEvent(const AValue: string);
    procedure SetKey(const AValue: string);
    procedure SetNothing(AValue: Boolean);
    procedure SetTokenRequestType(AValue: TRDWTokenRequest);
    procedure SetTokenType(AValue: TRDWTokenType);
  public
    /// When the token was made; 0 without a token.
    property BeginTime: TDateTime read GetBeginTime;
    /// When the token expires; 0 when it does not.
    property EndTime: TDateTime read GetEndTime;
    /// Route that gives the token.
    property GetTokenEvent: string read GetGetTokenEvent write SetGetTokenEvent;
    { What the server put in the token, as RDW gave it: a JSON with the text in base64
      (secrets) and its md5 }
    property Secrets: string read GetSecrets;
    /// No effect: RAL asks for another token when the server refuses the one it has.
    property AutoRenewToken: Boolean read GetTrue write SetNothing;
    /// No effect: the token goes in the Authorization header.
    property Key: string read GetKey write SetKey;
    property TokenRequestType: TRDWTokenRequest read GetTokenRequestType write SetTokenRequestType;
    property TokenType: TRDWTokenType read GetTokenType write SetTokenType;
  end;

/// AClient logs in by token from here on.
procedure RDWUseToken(AClient: TRALClient);

implementation

procedure RDWUseToken(AClient: TRALClient);
var
  vToken: TComponent;
  vOwner: TComponent;
begin
  if AClient.Authentication is TRALClientJWTAuth then
    Exit;
  vToken := nil;
  vOwner := AClient.Owner;
  if (vOwner <> nil) and (AClient.Name <> '') then
    vToken := vOwner.FindComponent(AClient.Name + 'Token');
  // one made here before
  if vToken = nil then
    vToken := AClient.FindComponent('RDWToken');
  if not (vToken is TRALClientJWTAuth) then
  begin
    vToken := TRALClientJWTAuth.Create(AClient);
    vToken.Name := 'RDWToken';
    TRALClientJWTAuth(vToken).Route := 'GetToken';
  end;
  AClient.Authentication := TRALClientJWTAuth(vToken);
end;

{ TRALMigRDWTokenHelper }

function TRALMigRDWTokenHelper.GetBeginTime: TDateTime;
begin
  Lock;
  try
    Result := Payload.IssuedAt;
  finally
    Unlock;
  end;
end;

function TRALMigRDWTokenHelper.GetEndTime: TDateTime;
begin
  Lock;
  try
    Result := Payload.Expiration;
  finally
    Unlock;
  end;
end;

function TRALMigRDWTokenHelper.GetGetTokenEvent: string;
begin
  Result := string(Route);
end;

procedure TRALMigRDWTokenHelper.SetGetTokenEvent(const AValue: string);
begin
  Route := StringRAL(AValue);
end;

function TRALMigRDWTokenHelper.GetSecrets: string;
var
  vText: string;
begin
  Result := '';
  vText := string(GetClaim('secrets'));
  if vText <> '' then
    Result := '{"secrets":"' + vText + '", "md5":"' + string(GetClaim('md5')) + '"}';
end;

function TRALMigRDWTokenHelper.GetTrue: Boolean;
begin
  Result := True;
end;

procedure TRALMigRDWTokenHelper.SetNothing(AValue: Boolean);
begin
  // RAL always does it
end;

function TRALMigRDWTokenHelper.GetKey: string;
begin
  Result := 'token';
end;

procedure TRALMigRDWTokenHelper.SetKey(const AValue: string);
begin
  // there is no param with the token
end;

function TRALMigRDWTokenHelper.GetTokenRequestType: TRDWTokenRequest;
begin
  Result := rdwtHeader;
end;

procedure TRALMigRDWTokenHelper.SetTokenRequestType(AValue: TRDWTokenRequest);
begin
  // always the header
end;

function TRALMigRDWTokenHelper.GetTokenType: TRDWTokenType;
begin
  Result := rdwJWT;
end;

procedure TRALMigRDWTokenHelper.SetTokenType(AValue: TRDWTokenType);
begin
  // always a JWT
end;

end.
