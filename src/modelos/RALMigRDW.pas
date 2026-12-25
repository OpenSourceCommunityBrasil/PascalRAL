{ RALMigRDW - written by the PascalRAL migrator.

  REST DataWare takes the class of a data module (ServerMethodClass), creates one
  data module for each request and calls the event of the URL on it. RAL calls a
  handler of an object that already exists. This unit keeps the original way of
  working on top of RAL routes, so the handlers of your project run as they were
  written:
    - every request gets its own data module, freed when the answer is ready:
      the connection and the queries of one request are not shared with another;
    - an event answers at /event and at /Component/event, under each prefix
      (the server context) it was given;
    - a parameter declared in the event that the client did not send is there,
      with its default value or empty, instead of nil;
    - the answer is application/json unless the handler says otherwise;
    - the check an event has of its own (OnAuthRequest) runs before it and may
      refuse the request, and the OnCreate of the component runs before both.

  Everything in it is plain RAL: rewrite the routes with CreateRoute and delete
  this unit whenever you want. }
unit RALMigRDW;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALServer, RALRoutes, RALRequest, RALResponse, RALParams, RALTypes, RALMIMETypes;

type
  { mroPureJSON: an empty answer goes out as an empty JSON object;
    mroRefuse: the event had a check of its own (OnAuthRequest) that was not
    converted, so it refuses every request until you write that check again }
  TRALMigRDWOption = (mroPureJSON, mroRefuse);
  TRALMigRDWOptions = set of TRALMigRDWOption;

  { The check an event has of its own: ARejected = True refuses the request with
    AStatusCode and AResultError. ARequestHeader has the headers of the request;
    what is added to it goes in the answer. }
  TRALMigRDWAuthRequest = procedure(ARequest: TRALRequest; var ARejected: Boolean;
    var AResultError: string; var AStatusCode: Integer; ARequestHeader: TStringList) of object;
  /// OnCreate of the component the events were in.
  TRALMigRDWCreate = procedure(ASelf: TComponent) of object;

  TRALMigRDWRoutes = class;

  /// One event: creates the data module, calls its handler and frees it.
  TRALMigRDWEvent = class
  private
    FAuthHandler: string;
    FHandler: string;
    FName: string;
    FOptions: TRALMigRDWOptions;
    FParams: TStringList;
    FRoutes: TRALMigRDWRoutes;
    /// Runs the check of the event; False when it refused and answered.
    function Allowed(AModule: TObject; ARequest: TRALRequest; AResponse: TRALResponse): Boolean;
    procedure CreateMissingParams(ARequest: TRALRequest);
  public
    constructor Create(ARoutes: TRALMigRDWRoutes; const AName, AHandler: string;
      const AParams: array of string; AOptions: TRALMigRDWOptions);
    destructor Destroy; override;
    /// Handler of the routes of the event.
    procedure Reply(ARequest: TRALRequest; AResponse: TRALResponse);
    /// Name of the event.
    property Name: string read FName;
  end;

  /// The events of one component of a data module class.
  TRALMigRDWRoutes = class(TRALModuleRoutes)
  private
    FClass: TComponentClass;
    FComponent: string;
    FContextName: string;
    FCreateHandler: string;
    FEvents: TList;
    FPrefixes: string;
    procedure CheckHandler(const AHandler, AEvent: string);
    function GetClassModule: string;
    procedure SetCreateHandler(const AValue: string);
  protected
    function DefaultContentType: StringRAL; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Adds the event AName, answered by the published method AHandler of the data
      module. AParams are the declared parameters: 'name', 'name=default' or
      'name|alias'. APublic are the methods that need no authentication. An event
      that is already there is left as it is. }
    procedure AddEvent(const AName, AHandler: string; const AParams: array of string;
      AMethods: TRALMethods = [amALL]; AOptions: TRALMigRDWOptions = [];
      APublic: TRALMethods = []);
    /// The published method AHandler (TRALMigRDWAuthRequest) decides whether the event runs.
    procedure AddAuthRequest(const AName, AHandler: string);
    /// Name of the class of the data module that answers.
    property ClassModule: string read GetClassModule;
    /// Published method (TRALMigRDWCreate) called on the data module before the event.
    property CreateHandler: string read FCreateHandler write SetCreateHandler;
    /// Class of the data module that answers.
    property ModuleClass: TComponentClass read FClass;
  end;


{ The routes of AComponent, a component of the data module class AClass, on
  AServer; made on the first call. AContextName is another name the component
  answers by. APrefixes is a list separated by commas ('/', '/,/context'). }
function RALMigRDWLink(AServer: TRALServer; AClass: TComponentClass;
  const AComponent, AContextName, APrefixes: string): TRALMigRDWRoutes;

{ The routes RALMigRDWLink made for AClass on AServer, the ones of its first
  component; nil when there are none }
function RALMigRDWRoutes(AServer: TRALServer; AClass: TComponentClass): TRALMigRDWRoutes;

{ The data module of AClass that serves ARequest: made on the first call, the same one
  in the login and in the event, and freed when the request ends }
function RALMigRDWModule(ARequest: TRALRequest; AClass: TComponentClass): TComponent;

{ Whether the event that is running in this thread was declared to answer plain
  JSON (jmPureJSON) }
function RALMigRDWPureJSON: Boolean;

implementation

threadvar
  GPureJSON: Boolean;

type
  /// A data module kept for a request between its login and its event.
  TRALMigRDWKept = class
    Module: TComponent;
    Request: TRALRequest;
  end;

  TRALMigRDWKeeper = class
  private
    FKept: TList;
    FLock: TCriticalSection;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Add(ARequest: TRALRequest; AModule: TComponent);
    /// The module of ARequest, or nil; with ATake it leaves the list.
    function Find(ARequest: TRALRequest; AClass: TComponentClass; ATake: Boolean): TComponent;
    /// The request ended: frees what is left of it.
    procedure Finish(ARequest: TRALRequest);
  end;

var
  GKeeper: TRALMigRDWKeeper;

constructor TRALMigRDWKeeper.Create;
begin
  inherited Create;
  FKept := TList.Create;
  FLock := TCriticalSection.Create;
end;

destructor TRALMigRDWKeeper.Destroy;
var
  vInt: Integer;
begin
  for vInt := 0 to FKept.Count - 1 do
    TObject(FKept[vInt]).Free;
  FreeAndNil(FKept);
  FreeAndNil(FLock);
  inherited;
end;

procedure TRALMigRDWKeeper.Add(ARequest: TRALRequest; AModule: TComponent);
var
  vKept: TRALMigRDWKept;
begin
  vKept := TRALMigRDWKept.Create;
  vKept.Module := AModule;
  vKept.Request := ARequest;
  FLock.Enter;
  try
    FKept.Add(vKept);
  finally
    FLock.Leave;
  end;
  ARequest.AddFinishHandler(Finish);
end;

function TRALMigRDWKeeper.Find(ARequest: TRALRequest; AClass: TComponentClass;
  ATake: Boolean): TComponent;
var
  vInt: Integer;
  vKept: TRALMigRDWKept;
begin
  Result := nil;
  FLock.Enter;
  try
    for vInt := FKept.Count - 1 downto 0 do
    begin
      vKept := TRALMigRDWKept(FKept[vInt]);
      if (vKept.Request <> ARequest) or (vKept.Module.ClassType <> TClass(AClass)) then
        Continue;
      Result := vKept.Module;
      if ATake then
      begin
        FKept.Delete(vInt);
        vKept.Free;
      end;
      Exit;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TRALMigRDWKeeper.Finish(ARequest: TRALRequest);
var
  vInt: Integer;
  vKept: TRALMigRDWKept;
  vModules: TList;
begin
  vModules := TList.Create;
  try
    FLock.Enter;
    try
      for vInt := FKept.Count - 1 downto 0 do
      begin
        vKept := TRALMigRDWKept(FKept[vInt]);
        if vKept.Request <> ARequest then
          Continue;
        vModules.Add(vKept.Module);
        FKept.Delete(vInt);
        vKept.Free;
      end;
    finally
      FLock.Leave;
    end;
    // outside the lock: a module may take its time to close a connection
    for vInt := 0 to vModules.Count - 1 do
      TObject(vModules[vInt]).Free;
  finally
    vModules.Free;
  end;
end;

function RALMigRDWModule(ARequest: TRALRequest; AClass: TComponentClass): TComponent;
begin
  Result := GKeeper.Find(ARequest, AClass, False);
  if Result = nil then
  begin
    Result := AClass.Create(nil);
    GKeeper.Add(ARequest, Result);
  end;
end;

function RALMigRDWPureJSON: Boolean;
begin
  Result := GPureJSON;
end;

function RALMigRDWLink(AServer: TRALServer; AClass: TComponentClass;
  const AComponent, AContextName, APrefixes: string): TRALMigRDWRoutes;
var
  vInt: Integer;
  vRoutes: TRALMigRDWRoutes;
begin
  if AServer = nil then
    raise Exception.Create('RALMigRDW: the server was not created yet');
  for vInt := 0 to AServer.ComponentCount - 1 do
    if AServer.Components[vInt] is TRALMigRDWRoutes then
    begin
      vRoutes := TRALMigRDWRoutes(AServer.Components[vInt]);
      if (vRoutes.FClass = AClass) and SameText(vRoutes.FComponent, AComponent) and
         SameText(vRoutes.FPrefixes, APrefixes) then
      begin
        Result := vRoutes;
        Exit;
      end;
    end;
  Result := TRALMigRDWRoutes.Create(AServer);
  try
    Result.FClass := AClass;
    Result.FComponent := AComponent;
    Result.FContextName := AContextName;
    Result.FPrefixes := APrefixes;
    Result.Server := AServer;
  except
    Result.Free;
    raise;
  end;
end;

function RALMigRDWRoutes(AServer: TRALServer; AClass: TComponentClass): TRALMigRDWRoutes;
var
  vInt: Integer;
begin
  Result := nil;
  if AServer = nil then
    Exit;
  for vInt := 0 to AServer.ComponentCount - 1 do
    if (AServer.Components[vInt] is TRALMigRDWRoutes) and
       (TRALMigRDWRoutes(AServer.Components[vInt]).FClass = AClass) then
    begin
      Result := TRALMigRDWRoutes(AServer.Components[vInt]);
      Exit;
    end;
end;

{ TRALMigRDWEvent }

constructor TRALMigRDWEvent.Create(ARoutes: TRALMigRDWRoutes; const AName,
  AHandler: string; const AParams: array of string; AOptions: TRALMigRDWOptions);
var
  vInt: Integer;
begin
  inherited Create;
  FRoutes := ARoutes;
  FName := AName;
  FHandler := AHandler;
  FOptions := AOptions;
  FParams := TStringList.Create;
  for vInt := Low(AParams) to High(AParams) do
    FParams.Add(AParams[vInt]);
end;

destructor TRALMigRDWEvent.Destroy;
begin
  FreeAndNil(FParams);
  inherited;
end;

{ An answer with one param is that param alone, without its name: the name goes in a
  header, for the client that asks for another one }
procedure NameLoneParam(AResponse: TRALResponse);
var
  vInt: Integer;
  vParam: TRALParam;
begin
  if AResponse.Params.Count(rpkBODY) <> 1 then
    Exit;
  for vInt := 0 to AResponse.Params.Count - 1 do
  begin
    vParam := AResponse.Params.Index[vInt];
    // ral_*: the text of the answer, which is of no param
    if (vParam.Kind = rpkBODY) and (Pos('ral_', LowerCase(string(vParam.ParamName))) <> 1) then
    begin
      AResponse.Params.AddParam('X-RDW-Param', vParam.ParamName, rpkHEADER);
      Exit;
    end;
  end;
end;

procedure TRALMigRDWEvent.CreateMissingParams(ARequest: TRALRequest);

  { what the client sent under that name; a header of the same name is not a
    parameter of the event }
  function Sent(const AName: string): TRALParam;
  begin
    Result := nil;
    if AName = '' then
      Exit;
    Result := ARequest.Params.GetKind[StringRAL(AName), rpkQUERY];
    if Result = nil then
      Result := ARequest.Params.GetKind[StringRAL(AName), rpkFIELD];
    if Result = nil then
      Result := ARequest.Params.GetKind[StringRAL(AName), rpkBODY];
  end;

var
  vInt, vPos: Integer;
  vName, vAlias, vDefault: string;
  vParam: TRALParam;
begin
  for vInt := 0 to FParams.Count - 1 do
  begin
    vName := FParams[vInt];
    vDefault := '';
    vAlias := '';
    vPos := Pos('=', vName);
    if vPos > 0 then
    begin
      vDefault := Copy(vName, vPos + 1, MaxInt);
      vName := Copy(vName, 1, vPos - 1);
    end;
    vPos := Pos('|', vName);
    if vPos > 0 then
    begin
      vAlias := Copy(vName, vPos + 1, MaxInt);
      vName := Copy(vName, 1, vPos - 1);
    end;
    vParam := Sent(vName);
    if vParam = nil then
    begin
      vParam := Sent(vAlias);
      if vParam <> nil then
        ARequest.Params.AddRouteParam(StringRAL(vName), vParam.AsString)
      else
        ARequest.Params.AddRouteParam(StringRAL(vName), StringRAL(vDefault));
    end;
    if (vAlias <> '') and (Sent(vAlias) = nil) then
      ARequest.Params.AddRouteParam(StringRAL(vAlias), Sent(vName).AsString);
  end;
end;

function TRALMigRDWEvent.Allowed(AModule: TObject; ARequest: TRALRequest;
  AResponse: TRALResponse): Boolean;
var
  vError: string;
  vHeader, vSent: TStringList;
  vInt, vPos, vStatus: Integer;
  vMethod: TMethod;
  vParam: TRALParam;
  vRejected: Boolean;
begin
  Result := True;
  if FAuthHandler = '' then
    Exit;
  vRejected := False;
  vError := '';
  vStatus := 401;
  vHeader := TStringList.Create;
  vSent := TStringList.Create;
  try
    for vInt := 0 to ARequest.Params.Count - 1 do
    begin
      vParam := ARequest.Params.Index[vInt];
      if vParam.Kind = rpkHEADER then
        vHeader.Add(string(vParam.ParamName) + '=' + string(vParam.AsString));
    end;
    vSent.Assign(vHeader);
    vMethod.Data := AModule;
    vMethod.Code := AModule.MethodAddress(FAuthHandler);
    TRALMigRDWAuthRequest(vMethod)(ARequest, vRejected, vError, vStatus, vHeader);
    Result := not vRejected;
    if vRejected then
      AResponse.Answer(vStatus, StringRAL(vError), rctTEXTPLAIN);
    for vInt := 0 to vHeader.Count - 1 do
    begin
      vPos := Pos('=', vHeader[vInt]);
      if (vPos > 1) and (vSent.IndexOf(vHeader[vInt]) < 0) then
        AResponse.Params.AddParam(StringRAL(Copy(vHeader[vInt], 1, vPos - 1)),
          StringRAL(Copy(vHeader[vInt], vPos + 1, MaxInt)), rpkHEADER);
    end;
  finally
    FreeAndNil(vHeader);
    FreeAndNil(vSent);
  end;
end;

procedure TRALMigRDWEvent.Reply(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vModule: TComponent;
  vMethod: TMethod;
  vField: ^TObject;
  vPure: Boolean;
begin
  if mroRefuse in FOptions then
  begin
    AResponse.StatusCode := 403;
    AResponse.ResponseText := StringRAL('{"error":"the access check of ' + FName +
      ' was not converted yet"}');
    Exit;
  end;
  CreateMissingParams(ARequest);
  vPure := GPureJSON;
  GPureJSON := mroPureJSON in FOptions;
  // the login of the request may have made it
  vModule := GKeeper.Find(ARequest, FRoutes.FClass, True);
  if vModule = nil then
    vModule := FRoutes.FClass.Create(nil);
  try
    // the component left the form: code that names it finds these routes
    vField := vModule.FieldAddress(FRoutes.FComponent);
    if vField <> nil then
      vField^ := FRoutes;
    vMethod.Data := vModule;
    if FRoutes.CreateHandler <> '' then
    begin
      vMethod.Code := vModule.MethodAddress(FRoutes.CreateHandler);
      TRALMigRDWCreate(vMethod)(FRoutes);
    end;
    if not Allowed(vModule, ARequest, AResponse) then
      Exit;
    vMethod.Code := vModule.MethodAddress(FHandler);
    TRALOnReply(vMethod)(ARequest, AResponse);
    NameLoneParam(AResponse);
    if (mroPureJSON in FOptions) and (AResponse.StatusCode = 200) and
       (AResponse.Params.Count(rpkBODY) = 0) then
      AResponse.ResponseText := '{}';
  finally
    GPureJSON := vPure;
    FreeAndNil(vModule);
  end;
end;

{ TRALMigRDWRoutes }

constructor TRALMigRDWRoutes.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEvents := TList.Create;
end;

destructor TRALMigRDWRoutes.Destroy;
var
  vInt: Integer;
begin
  { out of the server first: no request is left in an event that is freed here }
  Server := nil;
  if FEvents <> nil then
    for vInt := 0 to FEvents.Count - 1 do
      TObject(FEvents[vInt]).Free;
  FreeAndNil(FEvents);
  inherited;
end;

function TRALMigRDWRoutes.DefaultContentType: StringRAL;
begin
  Result := rctAPPLICATIONJSON;
end;

procedure TRALMigRDWRoutes.CheckHandler(const AHandler, AEvent: string);
begin
  if FClass.MethodAddress(AHandler) = nil then
    raise Exception.CreateFmt('RALMigRDW: %s.%s, the handler of the event %s, is not a published method',
      [FClass.ClassName, AHandler, AEvent]);
end;

function TRALMigRDWRoutes.GetClassModule: string;
begin
  Result := FClass.ClassName;
end;

procedure TRALMigRDWRoutes.SetCreateHandler(const AValue: string);
begin
  CheckHandler(AValue, 'OnCreate');
  FCreateHandler := AValue;
end;

procedure TRALMigRDWRoutes.AddAuthRequest(const AName, AHandler: string);
var
  vInt: Integer;
begin
  CheckHandler(AHandler, AName);
  for vInt := 0 to FEvents.Count - 1 do
    if SameText(TRALMigRDWEvent(FEvents[vInt]).Name, AName) then
      TRALMigRDWEvent(FEvents[vInt]).FAuthHandler := AHandler;
end;

procedure TRALMigRDWRoutes.AddEvent(const AName, AHandler: string;
  const AParams: array of string; AMethods: TRALMethods; AOptions: TRALMigRDWOptions;
  APublic: TRALMethods);
var
  vEvent: TRALMigRDWEvent;
  vPrefixes: TStringList;
  vInt: Integer;

  procedure AddRoute(const ARoute: string);
  var
    vRoute: TRALRoute;
  begin
    vRoute := CreateRoute(StringRAL(ARoute), vEvent.Reply);
    vRoute.AllowedMethods := AMethods;
    if APublic <> [] then
      vRoute.SkipAuthMethods := APublic;
  end;

begin
  for vInt := 0 to FEvents.Count - 1 do
    if SameText(TRALMigRDWEvent(FEvents[vInt]).Name, AName) then
      Exit;
  CheckHandler(AHandler, AName);
  vEvent := TRALMigRDWEvent.Create(Self, AName, AHandler, AParams, AOptions);
  FEvents.Add(vEvent);
  vPrefixes := TStringList.Create;
  try
    vPrefixes.Delimiter := ',';
    vPrefixes.StrictDelimiter := True;
    vPrefixes.DelimitedText := FPrefixes;
    for vInt := 0 to vPrefixes.Count - 1 do
    begin
      AddRoute(Trim(vPrefixes[vInt]) + '/' + AName);
      AddRoute(Trim(vPrefixes[vInt]) + '/' + FComponent + '/' + AName);
      if (FContextName <> '') and not SameText(FContextName, FComponent) then
        AddRoute(Trim(vPrefixes[vInt]) + '/' + FContextName + '/' + AName);
    end;
  finally
    FreeAndNil(vPrefixes);
  end;
end;

initialization
  GKeeper := TRALMigRDWKeeper.Create;

finalization
  FreeAndNil(GKeeper);

end.
