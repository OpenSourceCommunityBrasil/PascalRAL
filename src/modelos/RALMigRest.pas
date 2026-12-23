{ RALMigRest - written by the PascalRAL migrator.

  The REST DataWare REST client takes an absolute URL on every call
  (Client.Get('http://host:8082/rota?x=1', nil, False)); the RAL client takes a
  route that is added to its BaseURL. These functions split the URL into the
  two, make the call on the RAL client and give back what the original call
  gave: the status code and the body (as text or in a stream). Whoever wrote
  the call keeps writing it the same way.

  What the original did and this keeps:
    - the call goes to the host, port and scheme of the URL; the query string
      is sent as it came; the headers are the Name=Value lines of the list;
    - the text form raises an exception for an answer of 400 or more (the
      original raised EIdHTTPProtocolException), with the body in Body;
    - the stream form returns the status code, the body goes to the stream;
    - a server that does not answer raises an exception.
  What changes: the BaseURL and the request of the client are put back when the
  call ends, and the client engine is the RAL one (events of the original
  client, such as OnBeforeGet, are not called). You can delete this unit when
  you rewrite the calls with the RAL client. }
unit RALMigRest;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, RALClient, RALRequest, RALResponse, RALTypes;

type
  /// An answer of 400 or more, for the calls that return the text of the answer.
  ERALMigRestHTTP = class(Exception)
  private
    FBody: string;
    FCode: Integer;
  public
    constructor Create(ACode: Integer; const ABody: string);
    /// The body of the answer.
    property Body: string read FBody;
    /// The status code of the answer.
    property Code: Integer read FCode;
  end;

/// GET; returns the body as text.
function RALMigRestGetText(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings): string;
/// GET; returns the status code, the body goes to AResponse (may be nil).
function RALMigRestGet(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; AResponse: TStream): Integer;
/// DELETE; returns the status code, the body goes to AResponse (may be nil).
function RALMigRestDelete(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; AResponse: TStream): Integer;
/// POST; ABody and AResponse may be nil; returns the status code.
function RALMigRestPost(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream): Integer;
/// PUT; ABody and AResponse may be nil; returns the status code.
function RALMigRestPut(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream): Integer;
/// PATCH; ABody and AResponse may be nil; returns the status code.
function RALMigRestPatch(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream): Integer;

implementation

function Reason(ACode: Integer): string;
begin
  case ACode of
    400: Result := 'Bad Request';
    401: Result := 'Unauthorized';
    403: Result := 'Forbidden';
    404: Result := 'Not Found';
    405: Result := 'Method Not Allowed';
    409: Result := 'Conflict';
    500: Result := 'Internal Server Error';
    501: Result := 'Not Implemented';
    502: Result := 'Bad Gateway';
    503: Result := 'Service Unavailable';
  else
    Result := '';
  end;
end;

constructor ERALMigRestHTTP.Create(ACode: Integer; const ABody: string);
begin
  inherited Create(Trim(Format('HTTP/1.1 %d %s', [ACode, Reason(ACode)])));
  FCode := ACode;
  FBody := ABody;
end;

function HexValue(AChar: Char): Integer;
begin
  case AChar of
    '0'..'9': Result := Ord(AChar) - Ord('0');
    'a'..'f': Result := Ord(AChar) - Ord('a') + 10;
    'A'..'F': Result := Ord(AChar) - Ord('A') + 10;
  else
    Result := -1;
  end;
end;

{ %XX and + of a query string part, as the bytes of UTF-8 text }
function Decode(const AText: string): string;
var
  vBytes: AnsiString;
  vPos, vHigh, vLow: Integer;
begin
  vBytes := '';
  vPos := 1;
  while vPos <= Length(AText) do
  begin
    if AText[vPos] = '+' then
      vBytes := vBytes + ' '
    else if (AText[vPos] = '%') and (vPos + 2 <= Length(AText)) then
    begin
      vHigh := HexValue(AText[vPos + 1]);
      vLow := HexValue(AText[vPos + 2]);
      if (vHigh >= 0) and (vLow >= 0) then
      begin
        vBytes := vBytes + AnsiChar(Chr(vHigh * 16 + vLow));
        Inc(vPos, 2);
      end
      else
        vBytes := vBytes + AnsiChar(AText[vPos]);
    end
    else
      vBytes := vBytes + AnsiString(AText[vPos]);
    Inc(vPos);
  end;
  {$IFDEF FPC}
  Result := vBytes;
  {$ELSE}
  Result := UTF8ToString(vBytes);
  {$ENDIF}
end;

{ scheme://host:port, the route and the query string of a URL }
procedure SplitUrl(const AUrl: string; out ABase, ARoute, AQuery: string);
var
  vRest, vTail: string;
  vPos: Integer;
begin
  vRest := Trim(AUrl);
  AQuery := '';
  ARoute := '/';
  ABase := '';
  vPos := Pos('#', vRest);
  if vPos > 0 then
    vRest := Copy(vRest, 1, vPos - 1);
  vPos := Pos('?', vRest);
  if vPos > 0 then
  begin
    AQuery := Copy(vRest, vPos + 1, MaxInt);
    vRest := Copy(vRest, 1, vPos - 1);
  end;
  if (vRest <> '') and (vRest[1] = '/') then
  begin
    { only a route: the BaseURL of the client answers for the rest }
    ARoute := vRest;
    Exit;
  end;
  vPos := Pos('://', vRest);
  if vPos = 0 then
  begin
    ABase := 'http://';
    vTail := vRest;
  end
  else
  begin
    ABase := Copy(vRest, 1, vPos + 2);
    vTail := Copy(vRest, vPos + 3, MaxInt);
  end;
  vPos := Pos('/', vTail);
  if vPos = 0 then
    ABase := ABase + vTail
  else
  begin
    ABase := ABase + Copy(vTail, 1, vPos - 1);
    ARoute := Copy(vTail, vPos, MaxInt);
  end;
end;

procedure AddQuery(ARequest: TRALRequest; const AQuery: string);
var
  vList: TStringList;
  vInt, vPos: Integer;
  vItem: string;
begin
  if AQuery = '' then
    Exit;
  vList := TStringList.Create;
  try
    vList.Delimiter := '&';
    vList.StrictDelimiter := True;
    vList.DelimitedText := AQuery;
    for vInt := 0 to vList.Count - 1 do
    begin
      vItem := vList[vInt];
      if vItem = '' then
        Continue;
      vPos := Pos('=', vItem);
      if vPos = 0 then
        ARequest.AddQuery(StringRAL(Decode(vItem)), '')
      else
        ARequest.AddQuery(StringRAL(Decode(Copy(vItem, 1, vPos - 1))),
          StringRAL(Decode(Copy(vItem, vPos + 1, MaxInt))));
    end;
  finally
    FreeAndNil(vList);
  end;
end;

function Send(AClient: TRALClient; AMethod: TRALMethod; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream; out ABodyText: string): Integer;
var
  vSaved: TStringList;
  vResp: TRALResponse;
  vBase, vRoute, vQuery, vName, vValue: string;
  vInt: Integer;
  vBytes: TStringStream;
begin
  SplitUrl(AUrl, vBase, vRoute, vQuery);
  vSaved := TStringList.Create;
  vResp := nil;
  try
    vSaved.Assign(AClient.BaseURL);
    try
      if vBase <> '' then
      begin
        AClient.BaseURL.Clear;
        AClient.BaseURL.Add(vBase);
      end;
      AClient.Request.Clear;
      AddQuery(AClient.Request, vQuery);
      if AHeaders <> nil then
        for vInt := 0 to AHeaders.Count - 1 do
        begin
          vName := AHeaders.Names[vInt];
          vValue := AHeaders.ValueFromIndex[vInt];
          if (vName <> '') or (vValue <> '') then
            AClient.Request.AddHeader(StringRAL(vName), StringRAL(vValue));
        end;
      if (ABody <> nil) and (ABody.Size > 0) then
      begin
        ABody.Position := 0;
        vBytes := TStringStream.Create('');
        try
          vBytes.CopyFrom(ABody, ABody.Size);
          AClient.Request.AddBody(StringRAL(vBytes.DataString), 'application/json');
        finally
          FreeAndNil(vBytes);
        end;
      end;
      case AMethod of
        amPOST: AClient.Post(StringRAL(vRoute), vResp);
        amPUT: AClient.Put(StringRAL(vRoute), vResp);
        amPATCH: AClient.Patch(StringRAL(vRoute), vResp);
        amDELETE: AClient.Delete(StringRAL(vRoute), vResp);
      else
        AClient.Get(StringRAL(vRoute), vResp);
      end;
      Result := vResp.StatusCode;
      ABodyText := string(vResp.ResponseText);
      if (AResponse <> nil) and (vResp.ResponseStream <> nil) then
      begin
        vResp.ResponseStream.Position := 0;
        AResponse.CopyFrom(vResp.ResponseStream, vResp.ResponseStream.Size);
        AResponse.Position := 0;
      end;
    finally
      AClient.Request.Clear;
      AClient.BaseURL.Assign(vSaved);
      FreeAndNil(vResp);
    end;
  finally
    FreeAndNil(vSaved);
  end;
end;

function RALMigRestGetText(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings): string;
var
  vCode: Integer;
begin
  vCode := Send(AClient, amGET, AUrl, AHeaders, nil, nil, Result);
  if vCode >= 400 then
    raise ERALMigRestHTTP.Create(vCode, Result);
end;

function RALMigRestGet(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; AResponse: TStream): Integer;
var
  vText: string;
begin
  Result := Send(AClient, amGET, AUrl, AHeaders, nil, AResponse, vText);
end;

function RALMigRestDelete(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; AResponse: TStream): Integer;
var
  vText: string;
begin
  Result := Send(AClient, amDELETE, AUrl, AHeaders, nil, AResponse, vText);
end;

function RALMigRestPost(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream): Integer;
var
  vText: string;
begin
  Result := Send(AClient, amPOST, AUrl, AHeaders, ABody, AResponse, vText);
end;

function RALMigRestPut(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream): Integer;
var
  vText: string;
begin
  Result := Send(AClient, amPUT, AUrl, AHeaders, ABody, AResponse, vText);
end;

function RALMigRestPatch(AClient: TRALClient; const AUrl: string;
  AHeaders: TStrings; ABody, AResponse: TStream): Integer;
var
  vText: string;
begin
  Result := Send(AClient, amPATCH, AUrl, AHeaders, ABody, AResponse, vText);
end;

end.
