unit RALACMEHttp;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes,
  SysUtils,
  RALACMECommon,
  RALTypes, RALExceptions, RALClient, RALResponse;

type
  /// The HTTPS transport of the ACME client: a TRALClient, whatever its engine.
  TRALACMEHttp = class
  private
    FClient: TRALClient;
    FOwnsClient: Boolean;
  public
    { AClient is the client the requests go through (its engine and its TLS
      plugin are the user's); nil makes one of AEngineType, or of the first
      engine there is. }
    constructor Create(AClient: TRALClient; const AEngineType: string = '');
    destructor Destroy; override;
    function Request(
      const Method: string;
      const URL: string;
      const Body: string;
      TimeoutMs: Integer
    ): TRALACMEResponse;
  end;

implementation

constructor TRALACMEHttp.Create(AClient: TRALClient; const AEngineType: string);
var
  vList: TStringList;
begin
  inherited Create;
  FClient := AClient;
  if FClient = nil then
  begin
    FClient := TRALClient.Create(nil);
    FOwnsClient := True;
    try
      if AEngineType <> '' then
        FClient.EngineType := AEngineType
      else
      begin
        vList := TStringList.Create;
        try
          GetEngineList(vList);
          if vList.Count = 0 then
            raise ERALException.Create('No HTTP client engine is linked in: add one (Indy, fpHTTP, ...) to the project.');
          FClient.EngineType := vList.Names[0];
          if FClient.EngineType = '' then
            FClient.EngineType := vList[0];
        finally
          vList.Free;
        end;
      end;
      FClient.KeepCookies := False;
      FClient.UserAgent := 'PascalRAL-ACME/2.0';
    except
      FClient.Free;
      FClient := nil;
      raise;
    end;
  end;
end;

destructor TRALACMEHttp.Destroy;
begin
  if FOwnsClient then
    FClient.Free;
  inherited;
end;

function TRALACMEHttp.Request(
  const Method: string;
  const URL: string;
  const Body: string;
  TimeoutMs: Integer
): TRALACMEResponse;
var
  vResponse: TRALResponse;
  vMethod: TRALMethod;
  vSavedRedirects, vSavedTimeout: IntegerRAL;
begin
  if not SameText(Copy(URL, 1, 8), 'https://') then
    raise ERALException.Create('ACME endpoints must use HTTPS.');
  if TimeoutMs < 1 then
    raise ERALException.Create('HTTP deadline expired.');
  if Method = 'HEAD' then
    vMethod := amHEAD
  else if Method = 'POST' then
    vMethod := amPOST
  else if Method = 'GET' then
    vMethod := amGET
  else
    raise ERALException.Create('Unsupported HTTP method.');

  Result.Status := 0;
  Result.Body := '';
  Result.Nonce := '';
  Result.Location := '';
  Result.RetryAfter := '';

  vResponse := nil;
  vSavedRedirects := FClient.MaxRedirects;
  vSavedTimeout := FClient.RequestTimeout;
  try
    // a JWS names the URL it is for: a redirect would break the signature
    FClient.MaxRedirects := 0;
    FClient.RequestTimeout := TimeoutMs;
    FClient.Request.Clear;
    FClient.Request.AddHeader('Accept', 'application/json');
    if vMethod = amPOST then
      FClient.Request.AddBody(StringRAL(Body), 'application/jose+json');
    FClient.Execute(StringRAL(URL), vMethod, vResponse);
    if vResponse = nil then
      raise ERALException.Create('HTTPS request failed: no answer.');
    if vResponse.ErrorCode <> 0 then
      raise ERALException.Create('HTTPS request failed: ' + string(vResponse.ResponseText));
    Result.Status := vResponse.StatusCode;
    Result.Body := string(vResponse.ResponseText);
    Result.Nonce := string(vResponse.GetHeader('Replay-Nonce'));
    Result.Location := string(vResponse.GetHeader('Location'));
    Result.RetryAfter := string(vResponse.GetHeader('Retry-After'));
  finally
    FClient.MaxRedirects := vSavedRedirects;
    FClient.RequestTimeout := vSavedTimeout;
    vResponse.Free;
  end;
end;

end.
