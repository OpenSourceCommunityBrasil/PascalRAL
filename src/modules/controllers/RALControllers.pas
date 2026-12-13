{ Controllers by attributes: a class whose methods carry [GET], [POST]...
  becomes routes of a TRALControllerModule, its parameters filled from the
  path, the query, form fields, headers, cookies and the body (a header or a
  cookie only by [FromHeader]/[FromCookie]), its result written in the format
  Accept asks. Only where the compiler has attributes and extended RTTI
  (Delphi 2010 and later); the unit compiles empty elsewhere. }
unit RALControllers;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALTypes, RALServer, RALRoutes
  {$IF Defined(RALHasAttributes) and Defined(RALHasExtRTTI)}
  , TypInfo, Rtti, RALConsts, RALTools, RALJson, RALParams, RALRequest, RALResponse,
  RALObjectJSON, RALObjectBinding, RALObjectRTTI, RALFloatText
  {$IFEND};

{$IF Defined(RALHasAttributes) and Defined(RALHasExtRTTI)}
type
  /// The path of a controller (on the class) or of an action (on a method).
  PathAttribute = class(TCustomAttribute)
  private
    FPath: string;
  public
    /// The base path APath of a controller.
    constructor Create(const APath: string);

    /// The path; '{id}' and ':id' are both params.
    property Path: string read FPath;
  end;

  /// Base of the method attributes; APath is added to the controller's path.
  TRALHTTPMethodAttribute = class(TCustomAttribute)
  private
    FPath: string;
  public
    /// The route of the method, relative to the controller (empty: its base path).
    constructor Create(const APath: string = '');

    /// The method the attribute stands for.
    function Method: TRALMethod; virtual; abstract;

    /// The path of the action, after the controller's.
    property Path: string read FPath;
  end;

  /// GET.
  GETAttribute = class(TRALHTTPMethodAttribute)
  public
    function Method: TRALMethod; override;
  end;

  /// POST.
  POSTAttribute = class(TRALHTTPMethodAttribute)
  public
    function Method: TRALMethod; override;
  end;

  /// PUT.
  PUTAttribute = class(TRALHTTPMethodAttribute)
  public
    function Method: TRALMethod; override;
  end;

  /// DELETE.
  DELETEAttribute = class(TRALHTTPMethodAttribute)
  public
    function Method: TRALMethod; override;
  end;

  /// PATCH.
  PATCHAttribute = class(TRALHTTPMethodAttribute)
  public
    function Method: TRALMethod; override;
  end;

  /// The media type the action answers in (else the one Accept asks).
  ProducesAttribute = class(TCustomAttribute)
  private
    FMediaType: string;
  public
    /// Answers in AMediaType.
    constructor Create(const AMediaType: string);

    /// The media type.
    property MediaType: string read FMediaType;
  end;

  /// Base of the parameter source attributes; AName empty = the parameter's name.
  TRALParamSourceAttribute = class(TCustomAttribute)
  private
    FName: string;
  public
    /// The parameter comes from AName (empty: the parameter name).
    constructor Create(const AName: string = '');

    /// The name of the value in its source.
    property Name: string read FName;
  end;

  /// A path param ('{id}') only.
  FromPathAttribute = class(TRALParamSourceAttribute);
  { A query param only. Upgrade: since 2.0 it no longer reads a form field;
    drop the attribute for a parameter that comes from a form. }
  FromQueryAttribute = class(TRALParamSourceAttribute);
  /// A header.
  FromHeaderAttribute = class(TRALParamSourceAttribute);
  /// A cookie the request carried.
  FromCookieAttribute = class(TRALParamSourceAttribute);
  /// The body (the default for a class, record or array parameter).
  FromBodyAttribute = class(TCustomAttribute);

  /// Roles the action (or every action of the class) asks; see TRALRoute.Roles.
  RolesAttribute = class(TCustomAttribute)
  private
    FRoles: string;
  public
    /// Roles the route asks for, separated by commas.
    constructor Create(const ARoles: string);

    /// Roles separated by commas.
    property Roles: string read FRoles;
  end;

  /// The action takes requests without authentication.
  AllowAnonymousAttribute = class(TCustomAttribute);

  { The object the action returns belongs to someone else (a cache, a list
    that frees its items): it is written and never freed. The runner knows by
    itself only the request, the response, the controller, the body it handed
    in, a controller field's own value and a component with an owner; an item
    of a list the controller holds (Result := FItems[0]) or a child of the
    body needs this attribute. }
  KeepResultAttribute = class(TCustomAttribute);

  /// Where a parameter of an action comes from.
  TRALControllerSource = (
    /// The TRALRequest itself.
    csRequest,
    /// The TRALResponse itself.
    csResponse,
    /// The body ([FromBody], or a class, record or array).
    csBody,
    /// A cookie ([FromCookie]).
    csCookie,
    /// A header ([FromHeader]).
    csHeader,
    /// A param of the route's path only ([FromPath]).
    csPath,
    /// The query only ([FromQuery]; a route param of the name replaced it).
    csQuery,
    { No attribute: the path or the query, then a form field. Upgrade: since
      2.0 never a header or a cookie of the name; say [FromHeader] or
      [FromCookie] for those. }
    csAny);

  { A route that runs one method of a controller: creates the controller,
    fills the parameters, invokes, answers with the result. }
  TRALControllerRoute = class(TRALRoute)
  private
    FController: TClass;
    /// Offsets of the object fields of the controller.
    FFields: TArray<Integer>;
    /// The result is someone else's ([KeepResult]).
    FKeepResult: boolean;
    FMethod: TRttiMethod;
    /// Name of each parameter in its source.
    FNames: array of string;
    /// Parameters of the method.
    FParams: TArray<TRttiParameter>;
    /// Media type the method answers in.
    FProduces: string;
    /// Source of each parameter.
    FSources: array of TRALControllerSource;

    { Whether the runner frees AResult after the answer: not when it is the
      request, the response, the controller AInstance, a body object it
      handed in (AOwned), what an object field of the controller holds, a
      component with an owner, or the action has [KeepResult]. }
    function FreesResult(AResult, AInstance: TObject; ARequest: TRALRequest;
      AResponse: TRALResponse; AOwned: TList): boolean;
    function GetActionName: string;
    /// Makes AMethod the action and reads where its parameters come from.
    procedure SetAction(AMethod: TRttiMethod);
  public
    { Runs the action. An object it returns is written and then freed, except
      the objects FreesResult names: a new object is the common case. An
      action without a result answers 204 unless it answered through the
      TRALResponse parameter. }
    procedure Execute(ARequest: TRALRequest; AResponse: TRALResponse); override;

    /// The method of the action.
    property ActionName: string read GetActionName;
    /// The controller class.
    property Controller: TClass read FController;
  end;

  { A module whose routes come from controller classes: RegisterController
    reads the attributes of a class and creates one route per action. A
    controller is created per request (TRALObject, TComponent or any class
    with a parameterless constructor) and freed after it. }
  TRALControllerModule = class(TRALModuleRoutes)
  private
    FControllers: TStrings;

    procedure SetControllers(const AValue: TStrings);
  protected
    procedure Loaded; override;
    class function RouteClass: TRALRouteClass; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Creates the routes of the actions of AClass (an overload has its own); returns how many.
    function RegisterController(AClass: TClass): IntegerRAL;
  published
    { Names of controller classes (registered with RALRegisterController) whose
      routes are created when the module loads. }
    property Controllers: TStrings read FControllers write SetControllers;
    property Domain;
    property Server;
  end;

/// Makes AClass known by name to TRALControllerModule.Controllers.
procedure RALRegisterController(AClass: TClass);
/// The '{id}' params of APath written as ':id'.
function RALControllerPath(const APath: string): string;
{$IFEND}

implementation

{$IF Defined(RALHasAttributes) and Defined(RALHasExtRTTI)}
var
  /// RTTI context of the unit.
  gContext: TRttiContext;
  /// Controller classes registered, by name.
  gControllers: TStringList;

procedure RALRegisterController(AClass: TClass);
begin
  if gControllers.IndexOf(AClass.ClassName) < 0 then
    gControllers.AddObject(AClass.ClassName, TObject(AClass));
end;

function RALControllerPath(const APath: string): string;
var
  vInt: Integer;
begin
  Result := '';
  vInt := 1;
  while vInt <= Length(APath) do
  begin
    if APath[vInt] = '{' then
    begin
      Result := Result + ':';
      Inc(vInt);
      while (vInt <= Length(APath)) and (APath[vInt] <> '}') do
      begin
        Result := Result + APath[vInt];
        Inc(vInt);
      end;
    end
    else
      Result := Result + APath[vInt];
    Inc(vInt);
  end;
end;

/// A and B joined by one slash.
function JoinPath(const A, B: string): string;
begin
  if A = '' then
    Result := B
  else if B = '' then
    Result := A
  else if (A[Length(A)] = '/') and (B[1] = '/') then
    Result := A + Copy(B, 2, MaxInt)
  else if (A[Length(A)] <> '/') and (B[1] <> '/') then
    Result := A + '/' + B
  else
    Result := A + B;
  if (Result = '') or (Result[1] <> '/') then
    Result := '/' + Result;
end;

{ attributes }

constructor PathAttribute.Create(const APath: string);
begin
  inherited Create;
  FPath := APath;
end;

constructor TRALHTTPMethodAttribute.Create(const APath: string);
begin
  inherited Create;
  FPath := APath;
end;

function GETAttribute.Method: TRALMethod;
begin
  Result := amGET;
end;

function POSTAttribute.Method: TRALMethod;
begin
  Result := amPOST;
end;

function PUTAttribute.Method: TRALMethod;
begin
  Result := amPUT;
end;

function DELETEAttribute.Method: TRALMethod;
begin
  Result := amDELETE;
end;

function PATCHAttribute.Method: TRALMethod;
begin
  Result := amPATCH;
end;

constructor ProducesAttribute.Create(const AMediaType: string);
begin
  inherited Create;
  FMediaType := AMediaType;
end;

constructor TRALParamSourceAttribute.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

constructor RolesAttribute.Create(const ARoles: string);
begin
  inherited Create;
  FRoles := ARoles;
end;

{ conversion of text to a parameter's value }

{ AText converted to a value of AType, for the parameter AName; raises
  ERALObjectJSON, with a message that names it, when the text is not a value of
  the type (an unknown enumeration name, an integer out of the type's range). }
function TextToValue(const AText: string; AType: TRttiType; const AName: string): TValue;
var
  vInfo: PTypeInfo;
  vDate: TDateTime;
  vFloat: Extended;
  vDouble: Double;
  vFmt: TFormatSettings;
begin
  vInfo := AType.Handle;
  case AType.TypeKind of
    tkInteger:
      Result := TValue.FromOrdinal(vInfo, RALTextToOrdinal(UTF8Encode(AText), vInfo,
        UTF8Encode(AName)));
    tkInt64:
      Result := TValue.From<Int64>(RALTextToOrdinal(UTF8Encode(AText), vInfo,
        UTF8Encode(AName))).Cast(vInfo);
    tkFloat:
      if (vInfo = TypeInfo(TDateTime)) or (vInfo = TypeInfo(TDate)) then
      begin
        if not RALTryISO8601ToDateTime(UTF8Encode(AText), vDate) then
          raise ERALObjectJSON.CreateFmt(emObjectNotDate, [AName, Copy(AText, 1, 64)]);
        TValue.Make(@vDate, vInfo, Result);
      end
      else
      begin
        { a Double is the nearest one; the RTL reads the other float types }
        if (vInfo = TypeInfo(Double)) and
           (RALParseDouble(StringRAL(AText), vDouble) = rdpNumber) then
          Exit(TValue.From<Double>(vDouble));
        vFmt := FormatSettings;
        vFmt.DecimalSeparator := '.';
        if not TryStrToFloat(AText, vFloat, vFmt) then
          raise ERALObjectJSON.CreateFmt(emObjectNotNumber, [AName, Copy(AText, 1, 64)]);
        Result := TValue.From<Extended>(vFloat).Cast(vInfo);
      end;
    tkEnumeration:
      if vInfo = TypeInfo(Boolean) then
        Result := SameText(AText, 'true') or (AText = '1')
      else
        Result := TValue.FromOrdinal(vInfo, RALTextToOrdinal(UTF8Encode(AText), vInfo,
          UTF8Encode(AName)));
  else
    Result := TValue.From<string>(AText).Cast(vInfo);
  end;
end;

{ The text of the parameter AName that ASource reads from ARequest; '' when
  there is none. A path parameter is only what the route took from the path, a
  query parameter only the query: a header, cookie or field of the same name
  never stands in for them. }
function ParamText(ARequest: TRALRequest; ASource: TRALControllerSource;
  const AName: string): string;
var
  vParam: TRALParam;
begin
  if ASource = csHeader then
  begin
    Result := string(ARequest.GetHeader(StringRAL(AName)));
    Exit;
  end;
  if ASource = csCookie then
    vParam := ARequest.Params.GetKind[StringRAL(AName), rpkCOOKIE]
  else if ASource = csPath then
  begin
    { a route param comes first among the params of its name }
    vParam := ARequest.Params.Get[StringRAL(AName)];
    if (vParam <> nil) and not vParam.FromRoute then
      vParam := nil;
  end
  else
  begin
    vParam := ARequest.Params.GetKind[StringRAL(AName), rpkQUERY];
    if (vParam = nil) and (ASource = csAny) then
      vParam := ARequest.Params.GetKind[StringRAL(AName), rpkFIELD];
  end;
  if vParam = nil then
    Result := ''
  else
    Result := UTF8ToString(vParam.AsString);
end;

{ Every value of the query parameter AName (?id=1&id=2) as a dynamic array of
  AType, each converted by TextToValue; empty when there is none. }
function QueryArray(ARequest: TRALRequest; AType: TRttiDynamicArrayType;
  const AName: string): TValue;
var
  vValues: TRALParamValues;
  vData: Pointer;
  vLen: NativeInt;
  vInt: Integer;
begin
  vValues := ARequest.Params.ValuesOf(StringRAL(AName), [rpkQUERY]);
  vLen := Length(vValues);
  vData := nil;
  DynArraySetLength(vData, AType.Handle, 1, @vLen);
  try
    TValue.Make(@vData, AType.Handle, Result);
  finally
    // the TValue holds its own reference
    DynArrayClear(vData, AType.Handle);
  end;
  for vInt := 0 to vLen - 1 do
    Result.SetArrayElement(vInt, TextToValue(UTF8ToString(vValues[vInt]),
      AType.ElementType, AName));
end;

{ TRALControllerRoute }

function TRALControllerRoute.FreesResult(AResult, AInstance: TObject;
  ARequest: TRALRequest; AResponse: TRALResponse; AOwned: TList): boolean;
var
  vInt: Integer;
begin
  Result := False;
  if FKeepResult or (AResult = nil) or (AResult = AInstance) or (AResult = ARequest) or
     (AResult = AResponse) or (AOwned.IndexOf(AResult) >= 0) then
    Exit;
  if (AResult is TComponent) and (TComponent(AResult).Owner <> nil) then
    Exit;
  for vInt := 0 to High(FFields) do
    if PPointer(PByte(AInstance) + FFields[vInt])^ = Pointer(AResult) then
      Exit;
  Result := True;
end;

function TRALControllerRoute.GetActionName: string;
begin
  if FMethod = nil then
    Result := ''
  else
    Result := FMethod.Name;
end;

procedure TRALControllerRoute.SetAction(AMethod: TRttiMethod);
var
  vInt: Integer;
  vAttr, vSource: TCustomAttribute;
  vClass: TClass;
begin
  FMethod := AMethod;
  FKeepResult := False;
  for vAttr in AMethod.GetAttributes do
    if vAttr is KeepResultAttribute then
      FKeepResult := True;
  FParams := AMethod.GetParameters;
  SetLength(FNames, Length(FParams));
  SetLength(FSources, Length(FParams));
  for vInt := 0 to High(FParams) do
  begin
    vSource := nil;
    for vAttr in FParams[vInt].GetAttributes do
      if (vAttr is TRALParamSourceAttribute) or (vAttr is FromBodyAttribute) then
        vSource := vAttr;
    FNames[vInt] := FParams[vInt].Name;
    if (vSource is TRALParamSourceAttribute) and (TRALParamSourceAttribute(vSource).Name <> '') then
      FNames[vInt] := TRALParamSourceAttribute(vSource).Name;
    vClass := nil;
    if FParams[vInt].ParamType.TypeKind = tkClass then
      vClass := TRttiInstanceType(FParams[vInt].ParamType).MetaclassType;
    if (vClass <> nil) and vClass.InheritsFrom(TRALRequest) then
      FSources[vInt] := csRequest
    else if (vClass <> nil) and vClass.InheritsFrom(TRALResponse) then
      FSources[vInt] := csResponse
    { the body: asked for, or a class, record or array without a source }
    else if (vSource is FromBodyAttribute) or ((vSource = nil) and
       (FParams[vInt].ParamType.TypeKind in [tkClass, tkRecord, tkDynArray])) then
      FSources[vInt] := csBody
    else if vSource is FromHeaderAttribute then
      FSources[vInt] := csHeader
    else if vSource is FromCookieAttribute then
      FSources[vInt] := csCookie
    else if vSource is FromPathAttribute then
      FSources[vInt] := csPath
    else if vSource is FromQueryAttribute then
      FSources[vInt] := csQuery
    else
      FSources[vInt] := csAny;
  end;
end;

procedure TRALControllerRoute.Execute(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vArgs: array of TValue;
  vInt: Integer;
  vText: string;
  vInstance, vBody, vObj: TObject;
  vOwned: TList;
  vResult: TValue;
  vErrors: TStringList;
  vError: StringRAL;
  vStatus: IntegerRAL;
  vJSON: TRALJSONValue;
  vType: TRttiType;
begin
  if FMethod = nil then
  begin
    AResponse.Answer(HTTP_NotFound);
    Exit;
  end;
  vOwned := TList.Create;
  vErrors := TStringList.Create;
  vInstance := RALCreateObject(FController);
  try
    SetLength(vArgs, Length(FParams));
    for vInt := 0 to High(FParams) do
    begin
      vType := FParams[vInt].ParamType;
      case FSources[vInt] of
        csRequest:
          vArgs[vInt] := ARequest;
        csResponse:
          vArgs[vInt] := AResponse;
        csBody:
          if vType.TypeKind = tkClass then
          begin
            vBody := RALCreateObject(TRttiInstanceType(vType).MetaclassType);
            vOwned.Add(vBody);
            if not RALReadBody(ARequest, vBody, vError, vStatus) then
            begin
              AResponse.AnswerProblem(vStatus, vError);
              Exit;
            end;
            if not RALValidateObject(vBody, ValidationRules, vErrors) then
            begin
              RALAnswerValidation(ARequest, AResponse, RALObjectSettings.ValidationStatus, vErrors);
              Exit;
            end;
            vArgs[vInt] := vBody;
          end
          else
          begin
            try
              vJSON := TRALJSON.ParseJSON(ARequest.RequestText);
            except
              vJSON := nil;
            end;
            if vJSON = nil then
            begin
              AResponse.AnswerProblem(RALObjectSettings.UnreadableStatus,
                StringRAL(Format(emObjectUnreadable, ['not JSON'])));
              Exit;
            end;
            try
              try
                vArgs[vInt] := TRALObjectRTTI.ValueFromJSON(vJSON, vType.Handle,
                  RALObjectSettings.JSON);
              except
                on E: ERALObjectJSON do
                begin
                  AResponse.AnswerProblem(RALObjectSettings.UnreadableStatus,
                    StringRAL(Format(emObjectUnreadable, [E.Message])));
                  Exit;
                end;
              end;
            finally
              vJSON.Free;
            end;
          end;
      else
        try
          if (FSources[vInt] = csQuery) and (vType is TRttiDynamicArrayType) then
            vArgs[vInt] := QueryArray(ARequest, TRttiDynamicArrayType(vType), FNames[vInt])
          else
          begin
            vText := ParamText(ARequest, FSources[vInt], FNames[vInt]);
            if vText = '' then
              TValue.Make(nil, vType.Handle, vArgs[vInt])
            else
              vArgs[vInt] := TextToValue(vText, vType, FNames[vInt]);
          end;
        except
          { what the text says is wrong with it; anything else goes through the
            server's rules (ErrorText, ExceptionMap) }
          on E: ERALObjectJSON do
          begin
            AResponse.AnswerProblem(HTTP_BadRequest, StringRAL(E.Message));
            Exit;
          end;
        end;
      end;
    end;

    vResult := FMethod.Invoke(vInstance, vArgs);

    if FMethod.ReturnType = nil then
    begin
      { 204 only when the action answered nothing through the response }
      if (AResponse.StatusCode = HTTP_OK) and (not AResponse.Committed) and
         (AResponse.Upgrade = nil) and (AResponse.Params.Count([rpkBODY, rpkFIELD]) = 0) then
        AResponse.Answer(HTTP_NoContent, '', '');
    end
    else if AResponse.Committed then
    begin
      { the action streamed its answer: the result has nowhere to go }
      if vResult.IsObject and FreesResult(vResult.AsObject, vInstance, ARequest, AResponse,
         vOwned) then
        vResult.AsObject.Free;
    end
    else if vResult.IsObject then
    begin
      if FProduces <> '' then
      begin
        ARequest.Params.DelParam('Accept', rpkHEADER);
        ARequest.Params.AddParam('Accept', StringRAL(FProduces), rpkHEADER);
      end;
      vObj := vResult.AsObject;
      RALAnswerObject(ARequest, AResponse, AResponse.StatusCode, vObj,
        FreesResult(vObj, vInstance, ARequest, AResponse, vOwned));
    end
    else if (vResult.Kind in [tkString, tkLString, tkWString, tkUString]) and
            (FProduces <> '') and (Pos('json', FProduces) = 0) then
      AResponse.Answer(AResponse.StatusCode, UTF8Encode(vResult.AsString), StringRAL(FProduces))
    else
      AResponse.Answer(AResponse.StatusCode, TRALObjectRTTI.ValueToText(vResult,
        RALObjectSettings.JSON), 'application/json');
  finally
    for vInt := 0 to vOwned.Count - 1 do
      TObject(vOwned[vInt]).Free;
    vOwned.Free;
    vErrors.Free;
    vInstance.Free;
  end;
end;

{ TRALControllerModule }

constructor TRALControllerModule.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FControllers := TStringList.Create;
end;

destructor TRALControllerModule.Destroy;
begin
  FreeAndNil(FControllers);
  inherited;
end;

class function TRALControllerModule.RouteClass: TRALRouteClass;
begin
  Result := TRALControllerRoute;
end;

procedure TRALControllerModule.SetControllers(const AValue: TStrings);
begin
  FControllers.Assign(AValue);
end;

procedure TRALControllerModule.Loaded;
var
  vInt, vIdx: Integer;
begin
  inherited;
  for vInt := 0 to FControllers.Count - 1 do
  begin
    vIdx := gControllers.IndexOf(Trim(FControllers[vInt]));
    if vIdx >= 0 then
      RegisterController(TClass(gControllers.Objects[vIdx]));
  end;
end;

function TRALControllerModule.RegisterController(AClass: TClass): IntegerRAL;
var
  vType: TRttiType;
  vMethod: TRttiMethod;
  vAttr: TCustomAttribute;
  vBase, vClassRoles, vRoles, vProduces: string;
  vAnonymous, vClassAnonymous: boolean;
  vVerbs: TRALMethods;
  vSub: string;
  vRoute: TRALControllerRoute;
  vPass: Integer;
  vHasParam: boolean;
  vField: TRttiField;
  vFields: TArray<Integer>;
begin
  Result := 0;
  vType := gContext.GetType(AClass);
  { what the object fields of a controller hold is the controller's to free }
  vFields := nil;
  for vField in vType.GetFields do
    if (vField.FieldType <> nil) and (vField.FieldType.TypeKind = tkClass) then
    begin
      SetLength(vFields, Length(vFields) + 1);
      vFields[High(vFields)] := vField.Offset;
    end;
  vBase := '';
  vClassRoles := '';
  vClassAnonymous := False;
  for vAttr in vType.GetAttributes do
    if vAttr is PathAttribute then
      vBase := PathAttribute(vAttr).Path
    else if vAttr is RolesAttribute then
      vClassRoles := RolesAttribute(vAttr).Roles
    else if vAttr is AllowAnonymousAttribute then
      vClassAnonymous := True;
  // two passes, literal paths first: among routes of the same weight the first
  // wins, so /x/soma must come before /x/:id
  for vPass := 0 to 1 do
  for vMethod in vType.GetMethods do
  begin
    if vMethod.Parent <> vType then
      Continue;
    vVerbs := [];
    vSub := '';
    vRoles := vClassRoles;
    vProduces := '';
    vAnonymous := vClassAnonymous;
    for vAttr in vMethod.GetAttributes do
      if vAttr is TRALHTTPMethodAttribute then
      begin
        Include(vVerbs, TRALHTTPMethodAttribute(vAttr).Method);
        if TRALHTTPMethodAttribute(vAttr).Path <> '' then
          vSub := TRALHTTPMethodAttribute(vAttr).Path;
      end
      else if vAttr is PathAttribute then
        vSub := PathAttribute(vAttr).Path
      else if vAttr is RolesAttribute then
        vRoles := RolesAttribute(vAttr).Roles
      else if vAttr is ProducesAttribute then
        vProduces := ProducesAttribute(vAttr).MediaType
      else if vAttr is AllowAnonymousAttribute then
        vAnonymous := True;
    if vVerbs = [] then
      Continue;
    vHasParam := Pos('{', vBase + vSub) + Pos(':', vBase + vSub) > 0;
    if vHasParam <> (vPass = 1) then
      Continue;
    vRoute := TRALControllerRoute(NewRoute(StringRAL(RALControllerPath(JoinPath(vBase, vSub)))));
    vRoute.FController := AClass;
    vRoute.FFields := vFields;
    { the method itself, not its name: each overload runs its own }
    vRoute.SetAction(vMethod);
    vRoute.FProduces := vProduces;
    vRoute.Name := StringRAL(AClass.ClassName + '.' + vMethod.Name);
    vRoute.AllowedMethods := vVerbs;
    vRoute.Roles := StringRAL(vRoles);
    if vAnonymous then
      vRoute.SkipAuthMethods := [amALL];
    Inc(Result);
  end;
end;

initialization
  gContext := TRttiContext.Create;
  gControllers := TStringList.Create;

finalization
  FreeAndNil(gControllers);
  gContext.Free;
{$IFEND}

end.
