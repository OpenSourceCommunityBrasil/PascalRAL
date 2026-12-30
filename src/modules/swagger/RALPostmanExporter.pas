/// Writes a Postman collection of a server's routes.
unit RALPostmanExporter;

interface

uses
  Classes, SysUtils,
  RALJson, RALServer, RALTypes, RALAuthBase, RALAuthentication, RALRoutes, RALTools,
  RALMIMETypes;

type
  {$M+}
  /// Builds a Postman collection (v2.1) of a server's routes.
  TRALPostmanExporter = class
  private
    FAllowCORSVerbs: boolean;
  protected
    /// Authentication of the collection, from the server's.
    function getAuth(AServer: TRALServer): TRALJSONObject;
    /// The info section.
    function getInfo(AServer: TRALServer): TRALJSONObject;
    /// One request per route and method.
    function getItems(AServer: TRALServer): TRALJSONArray;
    /// Variables of the collection: the base URL and the credentials.
    function getVariables(AServer: TRALServer): TRALJSONArray;
    /// Adds the requests of ARoute to AItem.
    procedure RouteToJSON(AItem: TRALJSONArray; ARoute: TRALBaseRoute; AAuth: TRALAuthServer = nil);
  public
    /// Writes the collection of AServer to AFileName.
    procedure ExportToFile(AServer: TRALServer; AFileName: TFileName);
    /// Writes the collection of AServer to AStream.
    procedure ExportToStream(AServer: TRALServer; AStream: TStream); overload;
    /// The collection of AServer in a new stream the caller frees.
    function ExportToStream(AServer: TRALServer): TStream; overload;
  published
    /// Lists the OPTIONS methods too.
    property AllowCORSVerbs: boolean read FAllowCORSVerbs write FAllowCORSVerbs;
  end;
  {$M-}

implementation

{ TRALPostmanExporter }

procedure TRALPostmanExporter.ExportToFile(AServer: TRALServer; AFileName: TFileName);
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

function TRALPostmanExporter.ExportToStream(AServer: TRALServer): TStream;
begin
  Result := TMemoryStream.Create;
  ExportToStream(AServer, Result);
end;

procedure TRALPostmanExporter.ExportToStream(AServer: TRALServer; AStream: TStream);
var
  vJson, vAuth: TRALJSONObject;
  vBytes: TBytes;
begin
  vJson := TRALJSONObject.Create;
  try
    vJson.Add('info', getInfo(AServer));
    vJson.Add('variable', getVariables(AServer));
    vJson.Add('item', getItems(AServer));

    vAuth := getAuth(AServer);
    if vAuth <> nil then
      vJson.Add('auth', vAuth);

    vBytes := StringToBytesUTF8(vJson.ToJSON);
    AStream.Write(vBytes[0], Length(vBytes));
    AStream.Position := 0;
  finally
    FreeAndNil(vJson);
  end;
end;

function TRALPostmanExporter.getAuth(AServer: TRALServer): TRALJSONObject;
var
  vVar: TRALJSONObject;
  vItens: TRALJSONArray;
begin
  Result := TRALJSONObject.Create;
  if AServer.Authentication is TRALServerBasicAuth then
  begin
    Result.Add('type', 'basic');
    vItens := TRALJSONArray.Create;

    vVar := TRALJSONObject.Create;
    vVar.Add('key', 'password');
    vVar.Add('type', 'string');
    vVar.Add('value', '{{pass}}');

    vItens.Add(vVar);

    vVar := TRALJSONObject.Create;
    vVar.Add('key', 'username');
    vVar.Add('type', 'string');
    vVar.Add('value', '{{user}}');

    vItens.Add(vVar);
    Result.Add('basic', vItens);
  end
  else if AServer.Authentication is TRALServerJWTAuth then
  begin
    Result.Add('type', 'bearer');

    vItens := TRALJSONArray.Create;

    vVar := TRALJSONObject.Create;
    vVar.Add('key', 'token');
    vVar.Add('type', 'string');
    vVar.Add('value', '{{token}}');

    vItens.Add(vVar);
    Result.Add('bearer', vItens);
  end;
end;

function TRALPostmanExporter.getInfo(AServer: TRALServer): TRALJSONObject;
var
  vSchema: StringRAL;
  vpGUID: TGUID;
begin
  vSchema := 'https://schema.getpostman.com/json/collection/v2.1.0/collection.json';

  CreateGUID(vpGUID);

  // no _exporter_id: it held the address of the server object, read by anyone
  Result := TRALJSONObject.Create;
  Result.Add('_postman_id', StringRAL(GUIDToString(vpGUID)));
  { a server created in code has no Name: the program's name says what it is }
  if AServer.Name <> '' then
    Result.Add('name', StringRAL(AServer.Name))
  else
    Result.Add('name', StringRAL(ChangeFileExt(ExtractFileName(ParamStr(0)), '')));
  Result.Add('schema', vSchema);
end;

function TRALPostmanExporter.getItems(AServer: TRALServer): TRALJSONArray;
var
  vInt1, vInt2: IntegerRAL;
  vRoute: TRALRoute;
  vSubRoutes: TList;
  vSnap: TRALRouteSnapshot;
begin
  Result := TRALJSONArray.Create;

  // autenticacao
  if AServer.Authentication <> nil then
    RouteToJSON(Result, AServer.Authentication.AuthRoute, AServer.Authentication);

  // the server's routes, as published: one may be added while this runs
  vSnap := AServer.Routes.Live;
  for vInt1 := 0 to vSnap.Count - 1 do
  begin
    vRoute := vSnap[vInt1];
    RouteToJSON(Result, vRoute);
  end;

  // adicionando submodules
  for vInt1 := 0 to Pred(AServer.CountSubModules) do
  begin
    vSubRoutes := AServer.SubModule[vInt1].GetListRoutes;
    try
      for vInt2 := 0 to Pred(vSubRoutes.Count) do
      begin
        vRoute := TRALRoute(vSubRoutes.Items[vInt2]);
        RouteToJSON(Result, vRoute);
      end;
    finally
      FreeAndNil(vSubRoutes);
    end;
  end;
end;

function TRALPostmanExporter.getVariables(AServer: TRALServer): TRALJSONArray;
var
  vVar: TRALJSONObject;
begin
  Result := TRALJSONArray.Create;

  vVar := TRALJSONObject.Create;
  vVar.Add('key', 'ral_url');
  vVar.Add('type', 'string');
  vVar.Add('value', 'http://localhost:' + StringRAL(IntToStr(AServer.Port)));

  Result.Add(vVar);

  if AServer.Authentication <> nil then
  begin
    if AServer.Authentication is TRALServerBasicAuth then
    begin
      vVar := TRALJSONObject.Create;
      vVar.Add('key', 'user');
      vVar.Add('type', 'string');
      vVar.Add('value', '');

      Result.Add(vVar);

      vVar := TRALJSONObject.Create;
      vVar.Add('key', 'pass');
      vVar.Add('type', 'string');
      vVar.Add('value', '');

      Result.Add(vVar);
    end
    else if AServer.Authentication is TRALServerJWTAuth then
    begin
      vVar := TRALJSONObject.Create;
      vVar.Add('key', 'token');
      vVar.Add('type', 'string');
      vVar.Add('value', '');

      Result.Add(vVar);
    end;
  end;
end;

procedure TRALPostmanExporter.RouteToJSON(AItem: TRALJSONArray; ARoute: TRALBaseRoute;
                                          AAuth: TRALAuthServer);
var
  vRoute: TRALJSONObject;
  vStr: StringRAL;
  vAux1, vAux2, vAux5, vAux6: TRALJSONObject;
  vAux3, vAux4: TRALJSONArray;
  vMethod: TRALMethod;
  vFunc, vList: TStringList;
  vInt, vIdx: IntegerRAL;
  vRouteParam: TRALRouteParam;
  vStrRoute: StringRAL;
begin
  if ARoute = nil then
    Exit;

  for vMethod := Low(TRALMethod) to High(TRALMethod) do
  begin
    if (ARoute.IsMethodAllowed(vMethod)) and (vMethod <> amALL) then
    begin
      if (vMethod = amOPTIONS) and (not FAllowCORSVerbs) then
        Continue;
      // QUERY only where the route names it: amALL routes keep the classic methods
      if (vMethod = amQUERY) and (not (amQUERY in ARoute.AllowedMethods)) then
        Continue;

      vRoute := TRALJSONObject.Create;

      { the automatic name (ralroute0) says nothing: the description, else the path }
      if Pos('ralroute', string(ARoute.Name)) <> 1 then
        vRoute.Add('name', ARoute.Name)
      else if Trim(ARoute.Description.Text) <> '' then
        vRoute.Add('name', StringRAL(Trim(ARoute.Description.Strings[0])))
      else
        vRoute.Add('name', ARoute.GetFullRoute);

      vAux1 := TRALJSONObject.Create;
      if ARoute.IsMethodSkipped(vMethod) then
      begin
        vAux2 := TRALJSONObject.Create;
        vAux2.Add('type', 'noauth');

        vAux1.Add('auth', vAux2);
      end;

      vAux2 := TRALJSONObject.Create;

      vAux3 := TRALJSONArray.Create;
      vAux3.Add('{{ral_url}}');
      vAux2.Add('host', vAux3);

      vStrRoute := ARoute.GetFullRoute;

      vAux3 := TRALJSONArray.Create;
      vAux4 := nil;

      vList := TStringList.Create;
      try
        vStr := vStrRoute;
        if (vStr <> '') and (vStr[POSINISTR] = '/') then
          System.Delete(vStr, POSINISTR, 1);

        vList.LineBreak := '/';
        vList.Text := string(vStr);

        for vInt := 0 to Pred(vList.Count) do
        begin
          vStr := StringRAL(Trim(vList.Strings[vInt]));

          if (vStr <> '') and (vStr[POSINISTR] = ':') then
          begin
            vRouteParam := nil;
            vIdx := ARoute.URIParams.IndexOf(vStr);
            if vIdx >= 0 then
              vRouteParam := TRALRouteParam(ARoute.URIParams.Items[vIdx]);

            if vAux4 = nil then
              vAux4 := TRALJSONArray.Create;

            vAux5 := TRALJSONObject.Create;
            vAux5.Add('key', vStr);
            if vRouteParam <> nil then
              vAux5.Add('description', StringRAL(Trim(vRouteParam.Description.Text)));

            vAux4.Add(vAux5);
          end;

          vAux3.Add(vStr);
        end;
      finally
        FreeAndNil(vList);
      end;

      vAux2.Add('raw', '{{ral_url}}' + vStrRoute);
      vAux2.Add('path', vAux3);

      if vAux4 <> nil then
        vAux2.Add('variable', vAux4);

      case vMethod of
        amDELETE, amPOST, amPATCH, amPUT:
          begin
            vAux6 := nil;
            if ARoute.InputParams.Count > 0 then
            begin
              vAux6 := TRALJSONObject.Create;
              vAux6.Add('mode', 'formdata');
              vAux3 := TRALJSONArray.Create;
            end;

            for vInt := 0 to Pred(ARoute.InputParams.Count) do
            begin
              vRouteParam := TRALRouteParam(ARoute.InputParams.Items[vInt]);

              vAux5 := TRALJSONObject.Create;
              vAux5.Add('key', vRouteParam.ParamName);
              vAux5.Add('description', StringRAL(Trim(vRouteParam.Description.Text)));
              vAux5.Add('type', 'text');

              vAux3.Add(vAux5);
            end;

            if vAux6 <> nil then
            begin
              vAux6.Add('formdata', vAux3);
              vAux1.Add('body', vAux6);
            end;
          end;
        amGET:
          begin
            if ARoute.InputParams.Count > 0 then
              vAux3 := TRALJSONArray.Create;

            for vInt := 0 to Pred(ARoute.InputParams.Count) do
            begin
              vRouteParam := TRALRouteParam(ARoute.InputParams.Items[vInt]);

              vAux5 := TRALJSONObject.Create;
              vAux5.Add('key', vRouteParam.ParamName);
              vAux5.Add('description', StringRAL(vRouteParam.Description.Text));

              vAux3.Add(vAux5);
            end;

            if ARoute.InputParams.Count > 0 then
              vAux2.Add('query', vAux3);
          end;
      end;

      vAux1.Add('url', vAux2);
      vAux1.Add('method', RALMethodToHTTPMethod(vMethod));
      // a route marked Streaming answers Server-Sent Events
      if ARoute.Streaming then
      begin
        vAux3 := TRALJSONArray.Create;
        vAux5 := TRALJSONObject.Create;
        vAux5.Add('key', 'Accept');
        vAux5.Add('value', rctTEXTEVENTSTREAM);
        vAux3.Add(vAux5);
        vAux1.Add('header', vAux3);
      end;

      vRoute.Add('request', vAux1);

      if (AAuth <> nil) and (AAuth is TRALServerJWTAuth) and (vMethod <> amOPTIONS) then
      begin
        // event
        vAux3 := TRALJSONArray.Create;

        vAux1 := TRALJSONObject.Create;
        vAux1.Add('listen', 'test');
        vAux1.Add('type', 'text/javascript');

        vAux4 := TRALJSONArray.Create;

        vFunc := TStringList.Create;
        try
          vStr := TRALServerJWTAuth(AAuth).JSONKey;
          vFunc.Add('pm.test("setToken", function () {');
          vFunc.Add('    var jsonData = pm.response.json();');
          vFunc.Add(string('    pm.collectionVariables.set(''token'', jsonData.' + vStr + ');'));
          vFunc.Add('});');

          vAux4.Add(StringRAL(vFunc.Text));
        finally
          FreeAndNil(vFunc);
        end;

        vAux2 := TRALJSONObject.Create;
        vAux2.Add('exec', vAux4);

        vAux1.Add('script', vAux2);

        vAux3.Add(vAux1);
        vRoute.Add('event', vAux3);
      end;

      AItem.Add(vRoute)
    end;
  end;
end;

end.
