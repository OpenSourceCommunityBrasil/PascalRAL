{ A RAL server that listens on nothing: a program that already receives the requests
  through fcl-web (a TFPWebModule in a CGI, in a program with its own HTTP server or in
  an Apache module) hands each one over, and the routes, the authentication and the
  plugins answer it:

    procedure TMyModule.ModuleRequest(Sender: TObject; ARequest: TRequest;
      AResponse: TResponse; var Handled: Boolean);
    begin
      Server.HandleWebRequest(ARequest, AResponse);
      Handled := True;
    end;

  FPC only: in Delphi TRALWebBrokerServer does this for a TWebModule. A CGI program
  with no web module of its own uses TRALCGIServer. }
unit RALWebModuleServer;

interface

{$I ..\..\core\PascalRAL.inc}

uses
  Classes, SysUtils, DateUtils,
  httpDefs, httpProtocol,
  RALServer, RALRequest, RALResponse, RALTools, RALTypes, RALParams, RALConsts,
  RALMIMETypes, RALStream, RALResponsePages;

type
  { The server. Active starts its plugins, as in the other engines; set it before the
    first request. }
  TRALWebModuleServer = class(TRALServer)
  private
    FExtraHeaders: TStrings;

    procedure SetExtraHeaders(const AValue: TStrings);
  protected
    /// Copies the headers of the fcl-web request to the RAL one.
    procedure ReadHeaders(ARequest: TRequest; ARALRequest: TRALRequest); virtual;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Answers an fcl-web request.
    procedure HandleWebRequest(ARequest: TRequest; AResponse: TResponse);
  published
    /// Header names read besides the ones fcl-web lists (kept for Delphi parity).
    property ExtraHeaders: TStrings read FExtraHeaders write SetExtraHeaders;
  end;

implementation

{ TRALWebModuleServer }

constructor TRALWebModuleServer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FExtraHeaders := TStringList.Create;
  SetEngine('WebModule - Lazarus (FPC ' + {$I %FPCVERSION%} + ')');
end;

destructor TRALWebModuleServer.Destroy;
begin
  Active := False;
  FreeAndNil(FExtraHeaders);
  inherited Destroy;
end;

procedure TRALWebModuleServer.SetExtraHeaders(const AValue: TStrings);
begin
  FExtraHeaders.Assign(AValue);
end;

procedure TRALWebModuleServer.ReadHeaders(ARequest: TRequest; ARALRequest: TRALRequest);
var
  vHeader: THeader;
  vInt, vPos: IntegerRAL;
  vLine, vName: string;

  procedure Add(const AName, AValue: string);
  begin
    if (AValue <> '') and (ARALRequest.GetHeader(AName) = '') then
      ARALRequest.Params.AddParam(AName, AValue, rpkHEADER);
  end;

begin
  for vHeader := Succ(hhUnknown) to High(THeader) do
    if hdRequest in HTTPHeaderDirections[vHeader] then
      Add(HeaderName(vHeader), ARequest.GetHeader(vHeader));
  for vInt := 0 to ARequest.CustomHeaders.Count - 1 do
    Add(ARequest.CustomHeaders.Names[vInt], ARequest.CustomHeaders.ValueFromIndex[vInt]);
  for vInt := 0 to FExtraHeaders.Count - 1 do
    Add(Trim(FExtraHeaders[vInt]), ARequest.GetCustomHeader(Trim(FExtraHeaders[vInt])));
  // a CGI gets the headers in the environment, and fcl-web reads only the ones it knows
  if GetEnvironmentVariable('GATEWAY_INTERFACE') = '' then
    Exit;
  for vInt := 1 to GetEnvironmentVariableCount do
  begin
    vLine := GetEnvironmentString(vInt);
    vPos := Pos('=', vLine);
    vName := Copy(vLine, 1, vPos - 1);
    if Copy(vName, 1, 5) = 'HTTP_' then
      Add(StringReplace(Copy(vName, 6, MaxInt), '_', '-', [rfReplaceAll]), Copy(vLine, vPos + 1, MaxInt));
  end;
end;

procedure TRALWebModuleServer.HandleWebRequest(ARequest: TRequest; AResponse: TResponse);
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vCookies: TStringList;
  vInt: IntegerRAL;
  vQuery: string;
begin
  vRequest := CreateRequest;
  vResponse := CreateResponse;
  try
    try
      vRequest.ClientInfo.IP := ARequest.RemoteAddress;
      vRequest.ClientInfo.UserAgent := ARequest.UserAgent;
      vRequest.ContentType := ARequest.ContentType;
      vRequest.ContentSize := ARequest.ContentLength;
      vQuery := ARequest.PathInfo;
      if vQuery = '' then
        vQuery := '/';
      if ARequest.QueryString <> '' then
        vQuery := vQuery + '?' + ARequest.QueryString;
      vRequest.Query := vQuery;
      vRequest.Method := HTTPMethodToRALMethod(ARequest.Method);
      vRequest.Protocol := ARequest.ProtocolVersion;
      vRequest.Host := ARequest.Host;
      vRequest.HttpVersion := 'HTTP';

      ReadHeaders(ARequest, vRequest);
      if SameText(vRequest.GetHeader('X-Forwarded-Proto'), 'https') then
        vRequest.HttpVersion := 'HTTPS';
      vRequest.ContentEncoding := vRequest.GetHeader('Content-Encoding');
      vRequest.AcceptEncoding := vRequest.GetHeader('Accept-Encoding');
      vRequest.ContentEncription := vRequest.GetHeader('Content-Encription');
      vRequest.AcceptEncription := vRequest.GetHeader('Accept-Encription');
      vRequest.AddCookies(vRequest.Params.GetKind['Cookie', rpkHEADER].AsString);
      DecodeAuth(vRequest);

      ValidateRequest(vRequest, vResponse);
      if vResponse.StatusCode < HTTP_BadRequest then
        vRequest.SetWireBody(ARequest.Content);
      ProcessCommands(vRequest, vResponse);

      AResponse.ContentStream := vResponse.TakeWireStream;
      AResponse.FreeContentStream := True;
      vRequest.Finish;

      if vResponse.ContentEncription <> '' then
        vResponse.Params.AddParam('Content-Encription', vResponse.ContentEncription, rpkHEADER);
      if vResponse.ContentDisposition <> '' then
        vResponse.Params.AddParam('Content-Disposition', vResponse.ContentDisposition, rpkHEADER);
      vResponse.Params.AssignParams(AResponse.CustomHeaders, rpkHEADER, '=');
      vCookies := TStringList.Create;
      try
        vResponse.GetParamsCookies(vCookies, IncMinute(Now, CookieLife));
        for vInt := 0 to vCookies.Count - 1 do
          AResponse.CustomHeaders.Add('Set-Cookie=' + vCookies[vInt]);
      finally
        vCookies.Free;
      end;
      AResponse.ContentType := vResponse.ContentType;
      AResponse.ContentEncoding := vResponse.ContentEncoding;
      AResponse.Code := vResponse.StatusCode;
      AResponse.CodeText := RALHTTPReason(vResponse.StatusCode);
    except
      on E: Exception do
      begin
        AResponse.Code := HTTP_InternalError;
        AResponse.CodeText := RALHTTPReason(HTTP_InternalError);
        AResponse.ContentType := rctTEXTPLAIN;
        AResponse.Content := ErrorText(E);
        if Assigned(OnServerError) then
          OnServerError(E);
      end;
    end;
  finally
    vRequest.Free;
    vResponse.Free;
  end;
end;

end.
