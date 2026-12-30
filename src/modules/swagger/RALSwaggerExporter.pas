/// Writes the OpenAPI 3.1 document of a server's routes.
unit RALSwaggerExporter;

interface

uses
  Classes, SysUtils,
  RALJson, RALServer, RALTypes, RALAuthBase, RALAuthentication, RALRoutes, RALTools,
  RALMIMETypes, RALSwaggerModule;

type

  {$M+}
  /// Builds the OpenAPI document of a server and its modules.
  TRALSwaggerExporter = class
  private
    /// Schemas collected for the components section.
    FSchemas: TStrings;
    FSwaggerModule: TRALSwaggerModule;
  protected
    /// The components section: schemas and security schemes.
    function getComponents(AServer: TRALServer): TRALJSONObject;
    /// The info section, from SwaggerModule.
    function getInfo(AServer: TRALServer): TRALJSONObject;
    /// The paths section: every route of the server and its modules.
    function getPaths(AServer: TRALServer): TRALJSONObject;
    /// The security scheme of AAuth.
    function getSecurity(AAuth: TRALAuthServer): TRALJSONObject;
    /// The servers section, from ServersUrl.
    function getServers(AServer: TRALServer): TRALJSONArray;
    /// The tags: the Postman link (PostmanTag) and the route groups.
    function getTags(AServer: TRALServer): TRALJSONArray;
    /// Adds the operations of ARoute (of AModule, or the server) to AItem.
    procedure RouteToJSON(AItem: TRALJSONObject; AServer: TRALServer;
                          AModule: TRALModuleRoutes; ARoute: TRALBaseRoute);
  public
    constructor Create;
    destructor Destroy; override;

    /// Writes the document of AServer to AFileName.
    procedure ExportToFile(AServer: TRALServer; AFileName: TFileName);
    /// Writes the document of AServer to AStream; the overload returns a new stream.
    procedure ExportToStream(AServer: TRALServer; AStream: TStream); overload;
    /// The document of AServer in a new stream the caller frees.
    function ExportToStream(AServer: TRALServer): TStream; overload;
  published
    /// Module whose settings fill the document.
    property SwaggerModule: TRALSwaggerModule read FSwaggerModule write FSwaggerModule;
  end;
  {$M-}

implementation

/// Adds the OpenAPI type and, where it has one, the format of a route param type.
procedure AddSchemaType(AObject: TRALJSONObject; AType: TRALRouteParamType);
begin
  case AType of
    prtBoolean:
      AObject.Add('type', 'boolean');
    prtInteger:
      AObject.Add('type', 'integer');
    prtNumber:
      AObject.Add('type', 'number');
    prtDecimal:
    begin
      AObject.Add('type', 'string');
      AObject.Add('format', 'decimal');
    end;
    prtDate:
    begin
      AObject.Add('type', 'string');
      AObject.Add('format', 'date');
    end;
    prtTime:
    begin
      AObject.Add('type', 'string');
      AObject.Add('format', 'time');
    end;
    prtDateTime:
    begin
      AObject.Add('type', 'string');
      AObject.Add('format', 'date-time');
    end;
    prtBase64:
    begin
      AObject.Add('type', 'string');
      AObject.Add('format', 'byte');
    end;
  else
    AObject.Add('type', 'string');
  end;
end;

{ TRALSwaggerExporter }

procedure TRALSwaggerExporter.ExportToFile(AServer: TRALServer; AFileName: TFileName);
var
  vFile: TFileStream;
begin
  vFile := TFileStream.Create(AFileName, fmCreate);
  try
    ExportToStream(AServer, vFile);
  finally
    vFile.Free;
  end;
end;

procedure TRALSwaggerExporter.ExportToStream(AServer: TRALServer; AStream: TStream);
var
  vJson, vAux: TRALJSONObject;
  vArr: TRALJSONArray;
  vBytes: TBytes;
begin
  vJson := TRALJSONObject.Create;
  try
    vJson.Add('openapi', '3.1.0');
    vJson.Add('info', getInfo(AServer));

    vArr := getServers(AServer);
    if vArr <> nil then
      vJson.Add('servers', vArr);

    // the Postman tag and the groups of routes; nothing when there is neither
    vArr := getTags(AServer);
    if vArr.Count > 0 then
      vJson.Add('tags', vArr)
    else
      vArr.Free;
    vJson.Add('paths', getPaths(AServer));

    vAux := getComponents(AServer);
    if vAux <> nil then
      vJson.Add('components', vAux);

    vBytes := StringToBytesUTF8(vJson.ToJSON);
    AStream.Write(vBytes[0], Length(vBytes));
    AStream.Position := 0;
  finally
    FreeAndNil(vJson);
  end;
end;

function TRALSwaggerExporter.ExportToStream(AServer: TRALServer): TStream;
begin
  Result := TMemoryStream.Create;
  ExportToStream(AServer, Result);
end;

function TRALSwaggerExporter.getComponents(AServer: TRALServer): TRALJSONObject;
var
  vSchemas: TRALJSONObject;
begin
  Result := nil;
  if (FSchemas.Count = 0) and (AServer.Authentication = nil) then
    Exit;

  Result := TRALJSONObject.Create;

  vSchemas := nil;
  if FSchemas.Count > 0 then
    vSchemas := TRALJSONObject.Create;

  while FSchemas.Count > 0 do
  begin
    vSchemas.Add(StringRAL(FSchemas.Strings[0]), TRALJSONObject(FSchemas.Objects[0]));
    FSchemas.Delete(0);
  end;

  if vSchemas <> nil then
    Result.Add('schemas', vSchemas);

  if AServer.Authentication <> nil then
    Result.Add('securitySchemes', getSecurity(AServer.Authentication));
end;

function TRALSwaggerExporter.getInfo(AServer: TRALServer): TRALJSONObject;
var
  vjAux1: TRALJSONObject;
  vAux: StringRAL;
begin
  vAux := StringRAL(FSwaggerModule.SystemDescription.Text);
  vAux := StringRAL(StringReplace(string(vAux), #13#10, '<br/>', [rfReplaceAll]));
  vAux := StringRAL(StringReplace(string(vAux), #13, '<br/>', [rfReplaceAll]));
  vAux := StringRAL(StringReplace(string(vAux), #10, '<br/>', [rfReplaceAll]));

  Result := TRALJSONObject.Create;
  Result.Add('title', FSwaggerModule.Title);
  Result.Add('description', vAux);
  Result.Add('version', FSwaggerModule.SystemVersion);
  if SwaggerModule.TermsOfService <> '' then
    Result.Add('termsOfService', SwaggerModule.TermsOfService);

  if FSwaggerModule.EMail <> '' then
  begin
    vjAux1 := TRALJSONObject.Create;
    vjAux1.Add('email', SwaggerModule.EMail);

    Result.Add('contact', vjAux1);
  end;

  if (SwaggerModule.License.Name <> '') or (SwaggerModule.License.URL <> '') then
  begin
    vjAux1 := TRALJSONObject.Create;
    vjAux1.Add('name', SwaggerModule.License.Name);
    vjAux1.Add('url', SwaggerModule.License.URL);

    Result.Add('license', vjAux1);
  end;
end;

function TRALSwaggerExporter.getPaths(AServer: TRALServer): TRALJSONObject;
var
  vInt1, vInt2: IntegerRAL;
  vRoute: TRALRoute;
  vSubRoutes: TList;
  vSnap: TRALRouteSnapshot;
begin
  Result := TRALJSONObject.Create;
  try
    // authentication
    if AServer.Authentication <> nil then
      RouteToJSON(Result, AServer, nil, AServer.Authentication.AuthRoute);

    // the server's routes, as published: one may be added while this runs
    vSnap := AServer.Routes.Live;
    for vInt1 := 0 to vSnap.Count - 1 do
    begin
      vRoute := vSnap[vInt1];
      RouteToJSON(Result, AServer, nil, vRoute);
    end;

    // the modules' routes
    for vInt1 := 0 to Pred(AServer.CountSubModules) do
    begin
      vSubRoutes := AServer.SubModule[vInt1].GetListRoutes;
      try
        for vInt2 := 0 to Pred(vSubRoutes.Count) do
        begin
          vRoute := TRALRoute(vSubRoutes.Items[vInt2]);
          RouteToJSON(Result, AServer, AServer.SubModule[vInt1], vRoute);
        end;
      finally
        FreeAndNil(vSubRoutes);
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TRALSwaggerExporter.getSecurity(AAuth: TRALAuthServer): TRALJSONObject;
var
  vAuth: TRALJSONObject;
begin
  Result := TRALJSONObject.Create;

  if AAuth is TRALServerBasicAuth then
  begin
    vAuth := TRALJSONObject.Create;
    vAuth.Add('type', 'http');
    vAuth.Add('scheme', 'basic');

    Result.Add('ralAuth', vAuth);
  end
  else if AAuth is TRALServerJWTAuth then
  begin
    vAuth := TRALJSONObject.Create;
    vAuth.Add('type', 'http');
    vAuth.Add('scheme', 'bearer');
    vAuth.Add('bearerFormat', 'JWT');

    Result.Add('ralAuth', vAuth);
  end;
end;

function TRALSwaggerExporter.getServers(AServer: TRALServer): TRALJSONArray;
var
  vItem: TRALJSONObject;
  vInt: IntegerRAL;
begin
  Result := nil;
  if FSwaggerModule.ServersUrl.Count > 0 then
  begin
    Result := TRALJSONArray.Create;

    for vInt := 0 to Pred(FSwaggerModule.ServersUrl.Count) do
    begin
      vItem := TRALJSONObject.Create;
      vItem.Add('url', StringRAL(FSwaggerModule.ServersUrl.Strings[vInt]));

      Result.Add(vItem);
    end;
  end;
end;

function TRALSwaggerExporter.getTags(AServer: TRALServer): TRALJSONArray;
var
  vItem1, vItem2: TRALJSONObject;
  vInt: IntegerRAL;

  procedure AddGroups(AGroups: TRALRouteGroups);
  var
    vGroup: IntegerRAL;
    vTag: TRALJSONObject;
  begin
    if AGroups = nil then
      Exit;
    for vGroup := 0 to AGroups.Count - 1 do
    begin
      vTag := TRALJSONObject.Create;
      vTag.Add('name', AGroups[vGroup].Name);
      if Trim(AGroups[vGroup].Description.Text) <> '' then
        vTag.Add('description', StringRAL(Trim(AGroups[vGroup].Description.Text)));
      Result.Add(vTag);
    end;
  end;

begin
  Result := TRALJSONArray.Create;

  if SwaggerModule.PostmanTag then
  begin
    vItem2 := TRALJSONObject.Create;
    vItem2.Add('description', 'Postman Document');
    vItem2.Add('url', '.' + SwaggerModule.Domain + '/postman.json');

    vItem1 := TRALJSONObject.Create;
    vItem1.Add('name', 'Postman');
    vItem1.Add('description', 'Export API to Postman');
    vItem1.Add('externalDocs', vItem2);
    // inside the if: without the Postman tag vItem1 was never created
    Result.Add(vItem1);
  end;

  // a group of routes is a tag, with its description
  AddGroups(AServer.RouteGroups);
  for vInt := 0 to AServer.CountSubModules - 1 do
    AddGroups(AServer.SubModule[vInt].RouteGroups);
end;

procedure TRALSwaggerExporter.RouteToJSON(AItem: TRALJSONObject; AServer: TRALServer;
  AModule: TRALModuleRoutes; ARoute: TRALBaseRoute);
var
  vRoute, vAuth, vjMethod: TRALJSONObject;
  vAux1, vAux2: TRALJSONObject;
  vContent, vStream, vSchema: TRALJSONObject;
  vSecurity, vAuthTypes, vTags: TRALJSONArray;
  vMethod: TRALMethod;
  vStrMethod, vStrOperation, vStrRoute, vStrAux: StringRAL;
  vInt: IntegerRAL;
  vURIParams: TStringList;
  { what the route says of its own body and answer (OpenAPISchemas), for the
    method being written }
  vHasSchemas: boolean;
  vRequestSchema, vResponseSchema: StringRAL;
  vSuccess: IntegerRAL;

  { the JSON Schema text ASchema as the content object of application/json; nil
    when it does not parse to an object }
  function JSONContent(const ASchema: StringRAL): TRALJSONObject;
  var
    jcJSON: TRALJSONValue;
    jcMedia: TRALJSONObject;
  begin
    Result := nil;
    try
      jcJSON := TRALJSON.ParseJSON(ASchema);
    except
      Exit;
    end;
    if not (jcJSON is TRALJSONObject) then
    begin
      jcJSON.Free;
      Exit;
    end;
    jcMedia := TRALJSONObject.Create;
    jcMedia.Add('schema', jcJSON);
    Result := TRALJSONObject.Create;
    Result.Add(rctAPPLICATIONJSON, jcMedia);
  end;

  function getParameterStr(AParam: StringRAL; AType: StringRAL): TRALJSONObject;
  var
    rbAux1: TRALJSONObject;
  begin
    Result := TRALJSONObject.Create;
    Result.Add('name', AParam);
    Result.Add('in', AType);
    Result.Add('required', True);

    rbAux1 := TRALJSONObject.Create;
    rbAux1.Add('type', 'string');

    Result.Add('schema', rbAux1);
  end;

  function getParameter(AParam: TRALRouteParam; AType: StringRAL): TRALJSONObject;
  var
    rbAux1: TRALJSONObject;
  begin
    Result := TRALJSONObject.Create;
    Result.Add('name', AParam.ParamName);
    Result.Add('in', AType);
    Result.Add('description', StringRAL(AParam.Description.Text));
    Result.Add('required', (AParam.Required) or (AType = 'path'));

    rbAux1 := TRALJSONObject.Create;
    AddSchemaType(rbAux1, AParam.ParamType);

    Result.Add('schema', rbAux1);
  end;

  { the schema of AClassName in components/schemas, once; False when the
    objects package is not linked or does not know the class }
  function AddClassSchema(const AClassName: StringRAL; ARules: TRALValidationRules): boolean;
  var
    csText: StringRAL;
    csJSON: TRALJSONValue;
  begin
    Result := FSchemas.IndexOf(string(AClassName)) >= 0;
    if Result or not Assigned(RALObjectSchemaProvider) then
      Exit;
    csText := RALObjectSchemaProvider(AClassName, ARules);
    if csText = '' then
      Exit;
    csJSON := TRALJSON.ParseJSON(csText);
    Result := csJSON is TRALJSONObject;
    if Result then
      FSchemas.AddObject(string(AClassName), csJSON)
    else
      csJSON.Free;
  end;

  procedure getSchemaParameters;
  var
    spAux1, spAux2, spAux3: TRALJSONObject;
    spArr1: TRALJSONArray;
    spInt: IntegerRAL;
    spParam: TRALRouteParam;
  begin
    if FSchemas.IndexOf(LowerCase(string(ARoute.Name))) >= 0 then
      Exit;

    spAux1 := TRALJSONObject.Create;
    spAux1.Add('type', 'object');
    spAux1.Add('description', 'Schema of Route ' + ARoute.Name);

    spAux2 := TRALJSONObject.Create;
    spArr1 := nil;

    for spInt := 0 to Pred(ARoute.InputParams.Count) do
    begin
      spParam := TRALRouteParam(ARoute.InputParams.Items[spInt]);

      spAux3 := TRALJSONObject.Create;
      AddSchemaType(spAux3, spParam.ParamType);
      spAux3.Add('description', StringRAL(spParam.Description.Text));

      spAux2.Add(spParam.ParamName, spAux3);

      if (spParam.Required) then
      begin
        if spArr1 = nil then
          spArr1 := TRALJSONArray.Create;

        spArr1.Add(spParam.ParamName);
      end
    end;
    spAux1.Add('properties', spAux2);

    if spArr1 <> nil then
      spAux1.Add('required', spArr1);

    FSchemas.AddObject(LowerCase(string(ARoute.Name)), spAux1);
  end;

  procedure getRequestParameters;
  var
    rbAux1, rbAux2, rbAux3, rbAux4: TRALJSONObject;
    rbParameters: TRALJSONArray;
    rbInt, rbIdx: IntegerRAL;
    rbStr1: StringRAL;
    rbParam: TRALRouteParam;
  begin
    rbParameters := nil;

    case vMethod of
      amDELETE, amPOST, amPATCH, amPUT:
        begin
          rbAux3 := nil;
          if vHasSchemas and (vRequestSchema <> '') then
            rbAux3 := JSONContent(vRequestSchema);
          { a route that describes its own body documents it }
          if rbAux3 <> nil then
          begin
            rbAux4 := TRALJSONObject.Create;
            rbAux4.Add('required', True);
            rbAux4.Add('content', rbAux3);
            vjMethod.Add('requestBody', rbAux4);
          end
          { a route that reads its body into a class documents the class }
          else if (ARoute.BodyClass <> '') and AddClassSchema(ARoute.BodyClass,
             ARoute.ValidationRules) then
          begin
            rbAux1 := TRALJSONObject.Create;
            rbAux1.Add('$ref', '#/components/schemas/' + ARoute.BodyClass);
            rbAux2 := TRALJSONObject.Create;
            rbAux2.Add('schema', rbAux1);
            rbAux3 := TRALJSONObject.Create;
            rbAux3.Add(rctAPPLICATIONJSON, rbAux2);
            rbAux4 := TRALJSONObject.Create;
            rbAux4.Add('required', True);
            rbAux4.Add('content', rbAux3);
            vjMethod.Add('requestBody', rbAux4);
          end
          else if ARoute.InputParams.Count > 0 then
          begin
            rbAux1 := TRALJSONObject.Create;
            rbAux1.Add('$ref', '#/components/schemas/' + StringRAL(LowerCase(string(ARoute.Name))));

            rbAux2 := TRALJSONObject.Create;
            rbAux2.Add('schema', rbAux1);

            rbAux3 := TRALJSONObject.Create;
            rbAux3.Add('multipart/form-data', rbAux2);

            rbAux4 := TRALJSONObject.Create;
            rbAux4.Add('content', rbAux3);

            vjMethod.Add('requestBody', rbAux4);

            getSchemaParameters;
          end;
        end;
      amGET:
        begin
          if (rbParameters = nil) and (ARoute.InputParams.Count > 0) then
            rbParameters := TRALJSONArray.Create;

          for rbInt := 0 to Pred(ARoute.InputParams.Count) do
          begin
            rbParam := TRALRouteParam(ARoute.InputParams.Items[rbInt]);

            rbAux1 := getParameter(rbParam, 'query');
            rbParameters.Add(rbAux1);
          end;
        end;
    end;

    if (rbParameters = nil) and (vURIParams.Count > 0) then
      rbParameters := TRALJSONArray.Create;

    for rbInt := 0 to Pred(vURIParams.Count) do
    begin
      rbStr1 := StringRAL(vURIParams.Strings[rbInt]);
      rbIdx := ARoute.URIParams.IndexOf(rbStr1);
      if rbIdx >= 0 then
        rbAux1 := getParameter(TRALRouteParam(ARoute.URIParams.Items[rbIdx]), 'path')
      else
        rbAux1 := getParameterStr(StringRAL(vURIParams.Strings[rbInt]), 'path');
      rbParameters.Add(rbAux1);
    end;

    if rbParameters <> nil then
      vjMethod.Add('parameters', rbParameters)
  end;

begin
  if ARoute = nil then
    Exit;

  vStrRoute := ARoute.GetFullRoute;
  if (vStrRoute <> '') and (vStrRoute[POSINISTR] = '/') then
    System.Delete(vStrRoute, POSINISTR, 1);

  vURIParams := TStringList.Create;
  try
    // convertendo a route em operation
    vStrOperation := vStrRoute;
    vStrOperation := StringRAL(StringReplace(string(vStrOperation), '/', '_', [rfReplaceAll]));
    vStrOperation := StringRAL(StringReplace(string(vStrOperation), ':', '', [rfReplaceAll]));

    vURIParams.LineBreak := '/';
    vURIParams.Text := string(vStrRoute);
    vStrRoute := '';
    vInt := 0;
    while vInt < vURIParams.Count do
    begin
      vStrAux := StringRAL(vURIParams.Strings[vInt]);
      if (vStrAux <> '') and (vStrAux[POSINISTR] = ':') then
      begin
        System.Delete(vStrAux, POSINISTR, 1);
        vURIParams.Strings[vInt] := string(vStrAux);
        vStrAux := '{' + vStrAux + '}';
        vInt := vInt + 1;
      end
      else
      begin
        vURIParams.Delete(vInt);
      end;
      vStrRoute := vStrRoute + '/' + vStrAux;
    end;

    { one path item per path: two routes of one path (Server.Get and Server.Post
      make one each) put their methods in the same item, already in the paths,
      so nothing built here is left out of them }
    if AItem.Get(vStrRoute) is TRALJSONObject then
      vRoute := TRALJSONObject(AItem.Get(vStrRoute))
    else
    begin
      vRoute := TRALJSONObject.Create;
      AItem.Add(vStrRoute, vRoute);
    end;

    for vMethod := Low(TRALMethod) to High(TRALMethod) do
    begin
      if (ARoute.IsMethodAllowed(vMethod)) and (vMethod <> amALL) then
      begin
        if (vMethod = amOPTIONS) and (not SwaggerModule.AllowCORSVerbs) then
          Continue;
        { OpenAPI 3.1 has no QUERY operation (it arrives in 3.2): a route that
          takes it is documented by its other methods }
        if vMethod = amQUERY then
          Continue;

        // a method another route of the path documented first stays as it is
        vStrMethod := StringRAL(LowerCase(string(RALMethodToHTTPMethod(vMethod))));
        if vRoute.Get(vStrMethod) <> nil then
          Continue;

        vjMethod := TRALJSONObject.Create;
        vRoute.Add(vStrMethod, vjMethod);
        vHasSchemas := ARoute.OpenAPISchemas(vMethod, vRequestSchema, vResponseSchema,
          vSuccess);

        // the route's group is its tag; without one, the module or the server
        if ARoute.GetRouteGroup <> nil then
        begin
          vTags := TRALJSONArray.Create;
          vTags.Add(ARoute.GetRouteGroup.Name);

          vjMethod.Add('tags', vTags);
        end
        else if (AModule <> nil) and (AModule.Name <> '') then
        begin
          vTags := TRALJSONArray.Create;
          vTags.Add(StringRAL(AModule.Name));

          vjMethod.Add('tags', vTags);
        end
        else if (AModule = nil) and (AServer <> nil) and (AServer.Name <> '') then
        begin
          vTags := TRALJSONArray.Create;
          vTags.Add(StringRAL(AServer.Name));

          vjMethod.Add('tags', vTags);
        end;

        if FSwaggerModule.ShowCustomNames then
          vjMethod.Add('summary', ARoute.Name);

        vjMethod.Add('description', StringRAL(Trim(ARoute.Description.Text)));
        vjMethod.Add('operationId', vStrOperation + '_' + vStrMethod);

        getRequestParameters;

        if (AServer.Authentication <> nil) and (not ARoute.IsMethodSkipped(vMethod)) then
        begin
          vSecurity := TRALJSONArray.Create;

          vAuth := TRALJSONObject.Create;
          vAuthTypes := TRALJSONArray.Create;
          vAuth.Add('ralAuth', vAuthTypes);

          vSecurity.Add(vAuth);
          vjMethod.Add('security', vSecurity);
        end;

        vAux1 := TRALJSONObject.Create;;
        vAux2 := TRALJSONObject.Create;;
        vAux2.Add('description', 'successful operation');
        { a route marked Streaming answers in pieces: Server-Sent Events by
          what the route declares, the type an EventSource reads }
        if ARoute.Streaming then
        begin
          vSchema := TRALJSONObject.Create;
          vSchema.Add('type', 'string');
          vStream := TRALJSONObject.Create;
          vStream.Add('schema', vSchema);
          vContent := TRALJSONObject.Create;
          vContent.Add(rctTEXTEVENTSTREAM, vStream);
          vAux2.Add('content', vContent);
        end;

        if (ARoute.ResponseClass <> '') and not ARoute.Streaming and
           AddClassSchema(ARoute.ResponseClass, nil) then
        begin
          vSchema := TRALJSONObject.Create;
          vSchema.Add('$ref', '#/components/schemas/' + ARoute.ResponseClass);
          vStream := TRALJSONObject.Create;
          vStream.Add('schema', vSchema);
          vContent := TRALJSONObject.Create;
          vContent.Add(rctAPPLICATIONJSON, vStream);
          vAux2.Add('content', vContent);
        end;

        if vHasSchemas and (vResponseSchema <> '') and not ARoute.Streaming then
        begin
          vContent := JSONContent(vResponseSchema);
          if vContent <> nil then
            vAux2.Add('content', vContent);
        end;
        if vHasSchemas and (vSuccess > 0) then
          vAux1.Add(StringRAL(IntToStr(vSuccess)), vAux2)
        else
          vAux1.Add('200', vAux2);
        if (ARoute.BodyClass <> '') and Assigned(RALObjectSchemaProvider) and
           (vMethod in [amPOST, amPUT, amPATCH, amDELETE]) then
        begin
          vAux2 := TRALJSONObject.Create;
          vAux2.Add('description', 'the body could not be read');
          vAux1.Add('400', vAux2);
          if ARoute.ValidationRules.Count > 0 then
          begin
            vAux2 := TRALJSONObject.Create;
            vAux2.Add('description', 'the body breaks a validation rule (problem+json with errors)');
            vAux1.Add('422', vAux2);
          end;
        end;
        vjMethod.Add('responses', vAux1);
      end;
    end;
  finally
    FreeAndNil(vURIParams);
  end;
end;

constructor TRALSwaggerExporter.Create;
begin
  inherited;
  FSchemas := TStringList.Create;
end;

destructor TRALSwaggerExporter.Destroy;
begin
  FreeAndNil(FSchemas);
  inherited Destroy;
end;

end.
