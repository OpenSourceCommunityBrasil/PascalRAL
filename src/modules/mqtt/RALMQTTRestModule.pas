{ A module of any RAL HTTP server that reaches a TRALMQTTBroker: publish by
  POST, read retained messages, list clients and counters. The server's
  plugins and authentication apply to these routes as to any other, and the
  topic goes through the broker's Permissions with the HTTP user. }
unit RALMQTTRestModule;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE OBJFPC}{$H+}
{$ENDIF}
{$IFDEF DELPHIXE3UP}
  {$ZEROBASEDSTRINGS OFF}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALTypes, RALConsts, RALMIMETypes, RALServer, RALRoutes, RALRequest, RALResponse,
  RALParams, RALJson, RALMQTTTypes, RALMQTTTopic, RALMQTTBroker;

type
  { Routes, under Domain (default '/mqtt'):
    - POST publish/<topic>: the body is the content; qos (0-2) and retain
      (true/1) from the query or the headers X-MQTT-QoS and X-MQTT-Retain;
      403 for a $ topic, which is the broker's;
    - GET retained/<topic>: the retained message, 404 when there is none. Its
      type is the publisher's Content Type only for JSON, plain text and PNG
      or JPEG images, else application/octet-stream; X-MQTT-Content-Type
      carries what the publisher said, X-Content-Type-Options is nosniff;
    - GET clients: the identifiers of the connected clients, as JSON;
    - GET stats: the broker's counters, as JSON.
    A topic of several levels is the rest of the path, percent-decoded. A
    topic is judged by the broker's Permissions for the HTTP user (UserOf);
    without one the client is anonymous, taken only where the broker takes
    anonymous clients (AllowAnonymous, no authenticator): 403 otherwise. A
    topic too deep is 400, a retained message past the broker's limits 507 }
  TRALMQTTRestModule = class(TRALModuleRoutes)
  private
    FBroker: TRALMQTTBroker;
    /// Route that lists the clients.
    FClientsRoute: TRALRoute;
    /// Owner of the routes.
    FInternal: TRALRoutes;
    /// Route that publishes.
    FPublishRoute: TRALRoute;
    /// Route that reads a retained message.
    FRetainedRoute: TRALRoute;
    /// Route of the statistics.
    FStatsRoute: TRALRoute;

    /// Answers the connected clients as JSON.
    procedure DoClients(ARequest: TRALRequest; AResponse: TRALResponse);
    /// Publishes the body to the topic of the path.
    procedure DoPublish(ARequest: TRALRequest; AResponse: TRALResponse);
    /// Answers the retained message of the topic of the path.
    procedure DoRetained(ARequest: TRALRequest; AResponse: TRALResponse);
    /// Answers the broker statistics as JSON.
    procedure DoStats(ARequest: TRALRequest; AResponse: TRALResponse);
    /// Answers AStatus with AText as plain text.
    procedure Fail(AResponse: TRALResponse; AStatus: IntegerRAL; const AText: StringRAL);
    /// Value of the param AName, else of the header AHeader; empty when neither came.
    function ParamText(ARequest: TRALRequest; const AName, AHeader: StringRAL): StringRAL;
    /// Domain followed by AName.
    function Prefix(const AName: StringRAL): StringRAL;
    procedure SetBroker(AValue: TRALMQTTBroker);
    /// Topic of the path after APrefix, URL-decoded.
    function TopicOf(ARequest: TRALRequest; const APrefix: StringRAL): StringRAL;
    { User the broker permissions are checked for: the identity an authenticator
      accepted (Basic user, token subject), empty without one }
    function UserOf(ARequest: TRALRequest): StringRAL;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// The fixed routes, then publish/<topic> and retained/<topic> by prefix.
    function CanAnswerRoute(ARequest: TRALRequest; AResponse: TRALResponse): TRALRoute;
      override;
    /// The module's four routes (for Swagger and Postman); the caller frees the list.
    function GetListRoutes: TList; override;
  published
    /// The broker the routes reach.
    property Broker: TRALMQTTBroker read FBroker write SetBroker;
  end;

implementation

uses
  RALTools, RALUrlCoder;

{ The type a retained message is served as: the Content Type of its publisher
  only when it is one no browser runs as a page (bare, without parameters),
  else application/octet-stream - any client that may publish there chooses it,
  and the answer comes from the origin of the HTTP server }
function SafeContentType(const AType: StringRAL): StringRAL;
const
  cSafe: array[0..4] of StringRAL = (rctAPPLICATIONJSON, rctTEXTPLAIN,
    rctAPPLICATIONOCTETSTREAM, rctIMAGEPNG, rctIMAGEJPEG);
var
  vMedia: StringRAL;
  vPos, vInt: IntegerRAL;
begin
  vPos := Pos(StringRAL(';'), AType);
  if vPos > 0 then
    vMedia := RALTrim(Copy(AType, 1, vPos - 1))
  else
    vMedia := RALTrim(AType);
  for vInt := Low(cSafe) to High(cSafe) do
    if RALSameName(vMedia, cSafe[vInt]) then
    begin
      Result := cSafe[vInt];
      Exit;
    end;
  Result := rctAPPLICATIONOCTETSTREAM;
end;

const
  /// 507 Insufficient Storage (RFC 4918): the broker keeps no more retained messages.
  cInsufficientStorage = 507;
  /// Path of the publish route.
  cPublish = '/publish/';
  /// Path of the retained route.
  cRetained = '/retained/';

{ TRALMQTTRestModule }

constructor TRALMQTTRestModule.Create(AOwner: TComponent);

  function Add(const ARoute, AName, ADescription: StringRAL; AMethods: TRALMethods;
    AReply: TRALOnReply): TRALRoute;
  begin
    Result := TRALRoute(FInternal.Add);
    Result.Route := ARoute;
    Result.Name := AName;
    Result.Description.Text := string(ADescription);
    Result.AllowedMethods := AMethods;
    Result.OnReply := AReply;
  end;

begin
  inherited Create(AOwner);
  Domain := '/mqtt';
  // owned by the module, so their full path carries its Domain
  FInternal := TRALRoutes.Create(Self);
  FPublishRoute := Add('/publish', 'mqttpublish', 'Publishes the body to the topic after publish/',
    [amPOST], {$IFDEF FPC}@{$ENDIF}DoPublish);
  FRetainedRoute := Add('/retained', 'mqttretained', 'The retained message of the topic after retained/',
    [amGET, amHEAD], {$IFDEF FPC}@{$ENDIF}DoRetained);
  FClientsRoute := Add('/clients', 'mqttclients', 'Identifiers of the connected clients',
    [amGET, amHEAD], {$IFDEF FPC}@{$ENDIF}DoClients);
  FStatsRoute := Add('/stats', 'mqttstats', 'Counters of the broker',
    [amGET, amHEAD], {$IFDEF FPC}@{$ENDIF}DoStats);
end;

destructor TRALMQTTRestModule.Destroy;
begin
  SetBroker(nil);
  FreeAndNil(FInternal);
  inherited Destroy;
end;

procedure TRALMQTTRestModule.SetBroker(AValue: TRALMQTTBroker);
begin
  if FBroker = AValue then
    Exit;
  if FBroker <> nil then
    FBroker.RemoveFreeNotification(Self);
  FBroker := AValue;
  if FBroker <> nil then
    FBroker.FreeNotification(Self);
end;

procedure TRALMQTTRestModule.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FBroker) then
    FBroker := nil;
end;

function TRALMQTTRestModule.Prefix(const AName: StringRAL): StringRAL;
begin
  Result := Domain;
  if (Result <> '') and (Result[Length(Result)] = '/') then
    Delete(Result, Length(Result), 1);
  Result := Result + AName;
end;

function TRALMQTTRestModule.CanAnswerRoute(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALRoute;
var
  vPath: StringRAL;
begin
  Result := inherited CanAnswerRoute(ARequest, AResponse);
  if Result <> nil then
    Exit;
  vPath := ARequest.Query;
  if RALPosText(Prefix(cPublish), vPath) = 1 then
    Result := FPublishRoute
  else if RALPosText(Prefix(cRetained), vPath) = 1 then
    Result := FRetainedRoute
  else if RALSameName(vPath, Prefix('/clients')) then
    Result := FClientsRoute
  else if RALSameName(vPath, Prefix('/stats')) then
    Result := FStatsRoute;
  if (Result <> nil) and Assigned(OnBeforeAnswer) then
    OnBeforeAnswer(ARequest, AResponse);
end;

function TRALMQTTRestModule.GetListRoutes: TList;
var
  vInt: IntegerRAL;
begin
  Result := inherited GetListRoutes;
  for vInt := 0 to FInternal.Count - 1 do
    Result.Add(FInternal.Items[vInt]);
end;

function TRALMQTTRestModule.TopicOf(ARequest: TRALRequest; const APrefix: StringRAL): StringRAL;
var
  vPath: StringRAL;
begin
  vPath := ARequest.Query;
  // a path keeps '+' (RFC 3986), and it is the MQTT single-level wildcard
  Result := TRALHTTPCoder.DecodeURL(Copy(vPath, Length(Prefix(APrefix)) + 1, MaxInt), False);
end;

function TRALMQTTRestModule.UserOf(ARequest: TRALRequest): StringRAL;
begin
  { the user an authenticator of the server accepted (Basic's name, the token's
    subject...); a name in an Authorization header nobody checked is nobody's }
  if ARequest.HasIdentity then
    Result := ARequest.Identity.Name
  else
    Result := '';
end;

function TRALMQTTRestModule.ParamText(ARequest: TRALRequest;
  const AName, AHeader: StringRAL): StringRAL;
var
  vParam: TRALParam;
begin
  vParam := ARequest.ParamByName(AName);
  if vParam = nil then
    vParam := ARequest.ParamByName(AHeader);
  if vParam = nil then
    Result := ''
  else
    Result := vParam.AsString;
end;

procedure TRALMQTTRestModule.Fail(AResponse: TRALResponse; AStatus: IntegerRAL;
  const AText: StringRAL);
begin
  AResponse.Answer(AStatus, AText, rctTEXTPLAIN);
end;

procedure TRALMQTTRestModule.DoPublish(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vTopic, vValue: StringRAL;
  vQoS: IntegerRAL;
  vRetain: boolean;
  vPayload: TBytes;
  vStream: TStream;
begin
  if FBroker = nil then
  begin
    Fail(AResponse, HTTP_ServiceUnavailable, StringRAL(emMQTTRestNoBroker));
    Exit;
  end;
  vTopic := TopicOf(ARequest, cPublish);
  if not RALMQTTValidTopicName(vTopic) then
  begin
    Fail(AResponse, HTTP_BadRequest, StringRAL(Format(emMQTTInvalidTopic, [string(vTopic)])));
    Exit;
  end;
  // $ topics are the broker's, as for its MQTT clients
  if Pos(StringRAL('$'), vTopic) = 1 then
  begin
    Fail(AResponse, HTTP_Forbidden, StringRAL(emMQTTRestBrokerTopic));
    Exit;
  end;
  // an HTTP client nobody authenticated is an anonymous MQTT client
  if not FBroker.AllowedWithoutSession(UserOf(ARequest), vTopic, maWrite) then
  begin
    Fail(AResponse, HTTP_Forbidden, StringRAL(emMQTTRestForbidden));
    Exit;
  end;
  vValue := ParamText(ARequest, 'qos', 'X-MQTT-QoS');
  vQoS := StrToIntDef(string(vValue), 0);
  if (vQoS < 0) or (vQoS > 2) then
  begin
    Fail(AResponse, HTTP_BadRequest, StringRAL(emMQTTRestQoS));
    Exit;
  end;
  vValue := ParamText(ARequest, 'retain', 'X-MQTT-Retain');
  vRetain := RALSameName(vValue, 'true') or (vValue = '1');
  vPayload := nil;
  vStream := ARequest.RequestStream;
  if (vStream <> nil) and (vStream.Size > 0) then
  begin
    SetLength(vPayload, vStream.Size);
    vStream.Position := 0;
    vStream.ReadBuffer(vPayload[0], Length(vPayload));
  end;
  { what the broker refuses is the client's error: a topic too deep (400), a
    retained message past MaxRetainedMessages or MaxRetainedSize (507) }
  try
    FBroker.Publish(vTopic, vPayload, TRALMQTTQoS(vQoS), vRetain);
  except
    on E: ERALMQTTError do
    begin
      case E.ReasonCode of
        MQTTRC_TopicNameInvalid:
          Fail(AResponse, HTTP_BadRequest, StringRAL(E.Message));
        MQTTRC_QuotaExceeded:
          Fail(AResponse, cInsufficientStorage, StringRAL(E.Message));
      else
        raise;
      end;
      Exit;
    end;
  end;
  AResponse.Answer(HTTP_NoContent);
end;

procedure TRALMQTTRestModule.DoRetained(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vTopic, vType: StringRAL;
  vMessage: TRALMQTTBrokerMessage;
  vStream: TMemoryStream;
begin
  if FBroker = nil then
  begin
    Fail(AResponse, HTTP_ServiceUnavailable, StringRAL(emMQTTRestNoBroker));
    Exit;
  end;
  vTopic := TopicOf(ARequest, cRetained);
  if not RALMQTTValidTopicName(vTopic) then
  begin
    Fail(AResponse, HTTP_BadRequest, StringRAL(Format(emMQTTInvalidTopic, [string(vTopic)])));
    Exit;
  end;
  if not FBroker.AllowedWithoutSession(UserOf(ARequest), vTopic, maRead) then
  begin
    Fail(AResponse, HTTP_Forbidden, StringRAL(emMQTTRestForbidden));
    Exit;
  end;
  vMessage := FBroker.RetainedMessage(vTopic);
  if vMessage = nil then
  begin
    AResponse.Answer(HTTP_NotFound);
    Exit;
  end;
  try
    vType := '';
    if vMessage.Properties <> nil then
      vType := vMessage.Properties.ContentType;
    vStream := TMemoryStream.Create;
    if vMessage.Payload <> nil then
      vStream.WriteBuffer(vMessage.Payload[0], Length(vMessage.Payload));
    vStream.Position := 0;
    AResponse.Answer(HTTP_OK, vStream, SafeContentType(vType), True);
    // the publisher's Content Type, as it said it, for whoever wants it
    if vType <> '' then
      AResponse.AddHeader('X-MQTT-Content-Type', vType);
    AResponse.AddHeader('X-Content-Type-Options', 'nosniff');
  finally
    vMessage.Release;
  end;
end;

procedure TRALMQTTRestModule.DoClients(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vList: TStringList;
  vArray: TRALJSONArray;
  vInt: IntegerRAL;
begin
  if FBroker = nil then
  begin
    Fail(AResponse, HTTP_ServiceUnavailable, StringRAL(emMQTTRestNoBroker));
    Exit;
  end;
  vList := TStringList.Create;
  vArray := TRALJSONArray.Create;
  try
    FBroker.Clients(vList);
    for vInt := 0 to vList.Count - 1 do
      vArray.Add(StringRAL(vList[vInt]));
    AResponse.Answer(HTTP_OK, vArray.ToJson, rctAPPLICATIONJSON);
  finally
    vArray.Free;
    vList.Free;
  end;
end;

procedure TRALMQTTRestModule.DoStats(ARequest: TRALRequest; AResponse: TRALResponse);
const
  cNames: array[0..6] of StringRAL = ('messagesReceived', 'messagesSent', 'bytesReceived',
    'bytesSent', 'connectionsAccepted', 'connectionsRefused', 'messagesDropped');
var
  vObject: TRALJSONObject;
  vInt: IntegerRAL;
begin
  if FBroker = nil then
  begin
    Fail(AResponse, HTTP_ServiceUnavailable, StringRAL(emMQTTRestNoBroker));
    Exit;
  end;
  vObject := TRALJSONObject.Create;
  try
    vObject.Add('connections', Int64RAL(FBroker.ConnectionCount));
    vObject.Add('sessions', Int64RAL(FBroker.SessionCount));
    for vInt := Low(cNames) to High(cNames) do
      vObject.Add(cNames[vInt], FBroker.Statistic(vInt));
    AResponse.Answer(HTTP_OK, vObject.ToJson, rctAPPLICATIONJSON);
  finally
    vObject.Free;
  end;
end;

end.
