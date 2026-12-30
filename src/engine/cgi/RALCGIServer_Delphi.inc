/// Delphi part of RALCGIServer: CGI through Web.CGIApp.
uses
  {$IFDEF RALWindows}
    Windows,
  {$ENDIF}
  Classes, SysUtils, DateUtils,
  Web.HTTPApp, CGIApp, Web.WebBroker, Web.WebReq,
  RALServer, RALRequest, RALResponse, RALTools, RALTypes, RALParams, RALConsts,
  RALStream, RALNetwork;

type
  /// Web dispatcher that hands each CGI request to the server.
  TRALCGIServerHandler = class(TCustomWebDispatcher)
  private
    /// Handles the request through the RAL server.
    procedure OnDefaultAction(Sender: TObject; ARequest: TWebRequest;
                              AResponse: TWebResponse; var AHandled: Boolean);
  public
    constructor Create(AOwner: TComponent); override;
  end;

  /// CGI server engine (Delphi, Web.CGIApp).
  TRALCGIServer = class(TRALServer)
  protected
    procedure SetActive(const AValue: boolean); override;
  public
    constructor Create(AOwner : TComponent); override;
    destructor Destroy; override;

    { The address of the web server that started the program, as it tells
      it (SERVER_ADDR, or LOCAL_ADDR on IIS); the machine's otherwise. }
    function GetServerAddress(AMode: TRALIpMode = rimIPv4): StringRAL; override;
  end;

implementation

var
  /// The CGI application.
  FCGIApp : TCGIApplication;

{ The body as it arrived, bytes and all. TWebRequest.Content is a string
  decoded by the charset of the request, which a gzip or AES body does not
  survive; RawContent is the bytes - an AnsiString up to XE3 or so, TBytes
  since (XE5 checked), so the compiler picks the overload by what it is. Both
  keep the engine's own buffer, nothing is copied: a TBytesStream holds a
  reference to the array, a string view to the string }
procedure SetRawBody(ARequest: TRALRequest; const ARaw: TBytes); overload;
begin
  if Length(ARaw) > 0 then
    ARequest.SetWireBody(TBytesStream.Create(ARaw), boOwned);
end;

/// Gives ARaw to ARequest as its body.
procedure SetRawBody(ARequest: TRALRequest; const ARaw: AnsiString); overload;
begin
  ARequest.SetWireBody(RawByteString(ARaw));
end;

{ One cookie of GetParamsCookies, as Web.HTTPApp can send it. TWebResponse
  writes its custom headers by name (Values[Name]), so a second Set-Cookie line
  there went out as a copy of the first: each cookie goes into Cookies instead.
  TCookie has no Max-Age, so one becomes the moment it stands for, and SameSite
  is written when the cookie names one - as GetCookieText does. TCookie gained
  HttpOnly and SameSite late; below 10.4 they are not set }
procedure AddWebCookie(AResponse: TWebResponse; const ACookie: TRALCookie);
var
  vCookie: TCookie;
begin
  if ACookie.Name = '' then
    Exit;
  vCookie := AResponse.Cookies.Add;
  vCookie.Name := string(ACookie.Name);
  vCookie.Value := string(ACookie.Value);
  vCookie.Domain := string(ACookie.Domain);
  vCookie.Path := string(ACookie.Path);
  if ACookie.MaxAge < 0 then
    vCookie.Expires := EncodeDate(1970, 1, 1)
  else if ACookie.MaxAge > 0 then
    vCookie.Expires := IncSecond(RALDateTimeToGMT(Now), ACookie.MaxAge)
  else if ACookie.Expires <> 0 then
    { TCookie writes Expires as it is, with GMT after it; the line carried
      UTC, which GetRALCookieFromText brings to local time }
    vCookie.Expires := RALDateTimeToGMT(ACookie.Expires);
  vCookie.Secure := ACookie.Secure;
  {$IFDEF DELPHI10_4UP}
  vCookie.HttpOnly := ACookie.HttpOnly;
  case ACookie.SameSite of
    cssLax: vCookie.SameSite := 'Lax';
    cssNone: vCookie.SameSite := 'None';
    cssStrict: vCookie.SameSite := 'Strict';
  end;
  {$ENDIF}
end;

{ TRALCGIServer }

{$IFDEF RALWindows}
  /// Number of environment variables.
  function GetEnvironmentVariableCount : Integer;
  var
    hp,p : pchar;
  begin
    Result:=0;
    p := GetEnvironmentStrings;
    hp:=p;
    if (hp <> nil) then
    begin
      while hp^<>#0 do
      begin
        Inc(Result);
        hp := hp + strlen(hp) + 1;
      end;
    end;
    FreeEnvironmentStrings(p);
  end;

  /// Environment variable Index, as "name=value".
  function GetEnvironmentString(Index : Integer) : AnsiString;
  var
    hp,p : pchar;
  begin
    Result:='';
    p := GetEnvironmentStrings;
    hp := p;
    if (hp <> nil) then
    begin
      while (hp^ <> #0) and ( Index > 1) do
      begin
        Dec(Index);
        hp := hp + strlen(hp) + 1;
      end;
      if (hp^ <> #0) then
      begin
        Result := hp;
        SetCodePage(RawByteString(Result),CP_OEMCP,false);
      end;
    end;
    FreeEnvironmentStrings(p);
  end;
{$ELSE}
  /// Number of environment variables.
  function GetEnvironmentVariableCount : Integer;
  begin
    Result := 0; // todo
  end;

  /// Environment variable Index, as "name=value".
  function GetEnvironmentString(Index : Integer) : AnsiString;
  begin
    Result := ''; // todo
  end;
{$ENDIF}

constructor TRALCGIServer.Create(AOwner: TComponent);
begin
  inherited;
  FCGIApp := nil;
  SetEngine(StringRAL(Format('CGI - Delphi (RTL %d.%d)', [Trunc(RTLVersion),
    Round(Frac(RTLVersion) * 10)])));
end;

destructor TRALCGIServer.Destroy;
begin
  FCGIApp.Free;
  inherited;
end;

function TRALCGIServer.GetServerAddress(AMode: TRALIpMode): StringRAL;
begin
  { a CGI program listens on nothing: the web server that started it does,
    and it says which of its addresses took the request }
  Result := StringRAL(GetEnvironmentVariable('SERVER_ADDR'));
  if Result = '' then
    Result := StringRAL(GetEnvironmentVariable('LOCAL_ADDR'));
  if not RALIsIPAddress(Result, AMode) then
    Result := inherited GetServerAddress(AMode);
end;

procedure TRALCGIServer.SetActive(const AValue: boolean);
begin
  inherited;
  if AValue then begin
    FCGIApp := TCGIApplication.Create(Self);
    FCGIApp.Initialize;
    FCGIApp.WebModuleClass := TRALCGIServerHandler;
    FCGIApp.Run
  end
  else begin
    FreeAndNil(FCGIApp);
  end;
end;

{ TRALCGIServerHandler }

constructor TRALCGIServerHandler.Create(AOwner: TComponent);
var
  vItem : TWebActionItem;
begin
  inherited;
  vItem := Actions.Add;
  vItem.Default := True;
  vItem.PathInfo := '/';
  vItem.OnAction := OnDefaultAction;
end;

procedure TRALCGIServerHandler.OnDefaultAction(Sender: TObject;
  ARequest: TWebRequest; AResponse: TWebResponse; var AHandled: Boolean);
var
  vServer : TRALCGIServer;

  vRequest : TRALRequest;
  vResponse: TRALResponse;
  vAux1, vAux2: StringRAL;
  vInt, vPos: IntegerRAL;
  vCookies: TStringList;
begin
  vServer := TRALCGIServer(FCGIApp.Owner);

  vRequest := vServer.CreateRequest;
  vResponse := vServer.CreateResponse;
  try
    vRequest.ClientInfo.IP := ARequest.RemoteIP;
    vRequest.ClientInfo.MACAddress := '';
    vRequest.ClientInfo.UserAgent := ARequest.UserAgent;

    vRequest.ContentType := ARequest.ContentType;
    vRequest.ContentEncoding := ARequest.ContentEncoding;
    vRequest.AcceptEncoding := ARequest.GetFieldByName('HTTP_ACCEPT_ENCODING');
    vRequest.AcceptEncription := ARequest.GetFieldByName('HTTP_ACCEPT_ENCRIPTION');
    vRequest.ContentEncription := ARequest.GetFieldByName('HTTP_CONTENT_ENCRIPTION');
    vRequest.ContentSize := ARequest.ContentLength;

    vRequest.Query := ARequest.PathInfo;
    vAux2 := ARequest.GetFieldByName('QUERY_STRING');
    vRequest.Params.AppendParamsUrl(vAux2, rpkQUERY);

    { The version the FRONT-END server received, which is the only one that
      exists here: a CGI process never sees a socket. It is also the one place
      in RAL where HTTP/2 can turn up without any engine implementing it, since
      nginx or IIS may well have taken the request on h2 and handed it over as
      SERVER_PROTOCOL. Protocol/ProtocolVersion are two faces of one field, so
      this fills both.      Anything the parse does not recognise leaves rhvDefault. }
    vRequest.Protocol := ARequest.ProtocolVersion;
    { the scheme and the host, which every other engine fills and this one
      left empty: Request.URL came out as ':/' and the path. HTTPS is 'on'
      under TLS on Apache and IIS, 'off' or absent otherwise }
    vRequest.Host := ARequest.Host;
    if SameText(GetEnvironmentVariable('HTTPS'), 'on') then
      vRequest.HttpVersion := 'HTTPS'
    else
      vRequest.HttpVersion := 'HTTP';

    vRequest.Method := HTTPMethodToRALMethod(ARequest.Method);

    { the request's headers and nothing else of the environment: CGI hands
      them over as HTTP_ACCEPT_ENCODING and the like, plus CONTENT_TYPE and
      CONTENT_LENGTH without the prefix. Every other variable - PATH, the user
      name, whatever secret a deployment keeps there - became a form field, and
      ParamByName('path') answered the server's PATH to a client that sent none }
    for vInt := 1 to GetEnvironmentVariableCount do
    begin
      vAux1 := GetEnvironmentString(vInt);
      vPos := Pos('=', vAux1);
      vAux2 := Copy(vAux1, 1, vPos - 1);
      if Copy(vAux2, 1, 5) = 'HTTP_' then
        Delete(vAux2, 1, 5)
      else if (vAux2 <> 'CONTENT_TYPE') and (vAux2 <> 'CONTENT_LENGTH') then
        Continue;
      vRequest.Params.AddParam(StringReplace(vAux2, '_', '-', [rfReplaceAll]),
        Copy(vAux1, vPos + 1, Length(vAux1)), rpkHEADER);
    end;
    vRequest.AddCookies(vRequest.Params.GetKind['Cookie', rpkHEADER].AsString);

    { the plugins that act before the body is read - size limit, address lists,
      the key of an encrypted body - as every other engine runs them }
    vServer.ValidateRequest(vRequest, vResponse);
    if vResponse.StatusCode < HTTP_BadRequest then
      SetRawBody(vRequest, ARequest.RawContent);

    vServer.ProcessCommands(vRequest, vResponse);

    { first: only after it do ContentType and ContentEncoding say what was
      really done to the body }
    AResponse.ContentStream := vResponse.TakeWireStream;
    { the answer is built: what a plugin took for the request - a slot of
      the concurrency limit - goes back now, before the bytes go out }
    vRequest.Finish;

    if vResponse.AcceptEncoding <> '' then
      vResponse.Params.AddParam('Accept-Encoding', vResponse.AcceptEncoding, rpkHEADER);

    if vResponse.ContentEncription <> '' then
      vResponse.Params.AddParam('Content-Encription', vResponse.ContentEncription, rpkHEADER);

    if vResponse.ContentDisposition <> '' then
      vResponse.Params.AddParam('Content-Disposition', vResponse.ContentDisposition, rpkHEADER);

    vResponse.Params.AssignParams(AResponse.CustomHeaders, rpkHEADER, '=');

    { cookies never left this engine - AddCookie and the JWT UseCookie did
      nothing here. Built like every other engine's (GetParamsCookies) }
    vCookies := TStringList.Create;
    try
      vResponse.GetParamsCookies(vCookies, IncMinute(Now, vServer.CookieLife));
      for vInt := 0 to Pred(vCookies.Count) do
        AddWebCookie(AResponse, GetRALCookieFromText(vCookies[vInt]));
    finally
      FreeAndNil(vCookies);
    end;

    AResponse.Server := 'RAL_CGIDelphi';
    AResponse.ContentType := vResponse.ContentType;
    AResponse.ContentEncoding := vResponse.ContentEncoding;
    AResponse.StatusCode := vResponse.StatusCode;
    AResponse.FreeContentStream := True;
  finally
    FreeAndNil(vRequest);
    FreeAndNil(vResponse);
  end;
end;
