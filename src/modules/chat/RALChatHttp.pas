{ What the platform channels share to talk HTTP: requests on a client any thread may
  use, the Retry-After of the answer, a size-capped download that judges its redirects
  and small JSON, URL and hex helpers. }
unit RALChatHttp;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALTools, RALJson, RALClient, RALRequest, RALResponse, RALParams,
  RALChatMessage;

type
  /// What one HTTP call came to.
  TRALChatHttpReply = record
    /// True when no answer came (connection, timeout).
    Failed: Boolean;
    /// The HTTP status; 0 when Failed.
    Status: Integer;
    /// The body of the answer.
    Text: StringRAL;
    /// The Retry-After header in milliseconds; 0 when there is none.
    RetryAfterMs: Int64RAL;
    /// Why no answer came.
    Failure: StringRAL;
  end;

  /// Judges an address a download is redirected to: True lets the download go there.
  TRALChatUrlCheck = function(const AUrl: StringRAL): Boolean of object;

  { Runs the requests of a channel on a client - the linked one, or one of its own made
    from EngineType on first use - from any thread at once: each thread has its own
    request on the client. A download runs on a client of its own. }
  TRALChatHttp = class
  private
    FChannelName: StringRAL;
    FClient: TRALClient;
    FEngineType: string;
    /// Guards the lazy and shared state.
    FLock: TCriticalSection;
    /// The channel's own client, made on first use.
    FOwnClient: TRALClient;

    /// The client in use: the linked one or the channel's own.
    function Acquire: TRALClient;
  public
    constructor Create;
    destructor Destroy; override;

    { Sends one request and says how it came out; never raises. AHeaders are Name=Value
      lines; with AFileField the fields of AFields and the stream of AMedia go as a
      multipart, otherwise ABody goes as it is with AContentType. }
    procedure Call(AMethod: TRALMethod; const AUrl: StringRAL; AHeaders: TStrings;
      const ABody, AContentType: StringRAL; AFields: TRALJSONObject;
      const AFileField: StringRAL; AMedia: TRALChatMedia; out AReply: TRALChatHttpReply);
    { Gets AUrl on a client of its own, so it runs beside the channel's other calls, as
      RALChatDownload does; the caller frees the stream. }
    function Download(const AUrl: StringRAL; AHeaders: TStrings; AMaxSize: Int64RAL;
      ACheck: TRALChatUrlCheck = nil): TStream;
    { A client of its own for a thread of the channel (a long poll, a download), like the
      linked one; the caller frees it. }
    function NewClient: TRALClient;

    /// The name of the channel, for the error texts.
    property ChannelName: StringRAL read FChannelName write FChannelName;
    /// The linked client; nil to use the channel's own.
    property Client: TRALClient read FClient write FClient;
    /// The engine of the channel's own client; empty = the first registered.
    property EngineType: string read FEngineType write FEngineType;
  end;

/// The member AName of AParent as an object, or nil.
function RALChatJObj(AParent: TRALJSON; const AName: StringRAL): TRALJSONObject;
/// The member AName of AParent as an array, or nil.
function RALChatJArr(AParent: TRALJSON; const AName: StringRAL): TRALJSONArray;
/// A scalar value as text.
function RALChatJText(AValue: TRALJSON): StringRAL;
/// The member AName of AParent as text; empty when missing.
function RALChatJStr(AParent: TRALJSON; const AName: StringRAL): StringRAL;
/// The member AName of AParent as an integer; ADefault when missing.
function RALChatJInt(AParent: TRALJSON; const AName: StringRAL; ADefault: Int64): Int64;
/// Parses AText; nil when it is not JSON. The caller frees it.
function RALChatTryParse(const AText: StringRAL): TRALJSON;
/// Parses AText as a JSON object; nil when it is not one. The caller frees it.
function RALChatParseObject(const AText: StringRAL): TRALJSONObject;
/// Percent-encodes AText (UTF-8 bytes) for a URL or a form.
function RALChatUrlEncode(const AText: StringRAL): StringRAL;
/// Decodes a percent-encoded form value (plus is a space).
function RALChatUrlDecode(const AText: StringRAL): StringRAL;
/// The bytes of a hexadecimal text; empty when it is not hexadecimal of even length.
function RALChatHexToBytes(const AText: StringRAL): TBytes;
/// A Retry-After in seconds (maybe fractional) as milliseconds; 0 when not a number.
function RALChatSecondsToMs(const AText: StringRAL): Int64RAL;
{ The host of AUrl in lower case, without the port; empty when the address carries
  credentials (user:password@@host) or a backslash, which hide the real host from a
  check by name. }
function RALChatUrlHost(const AUrl: StringRAL): string;
{ Whether AHost (lower case, as RALChatUrlHost gives it) is one of AHosts, separated
  by commas, or a subdomain of one on a label boundary: "slack.com" and ".slack.com"
  both take files.slack.com, never evilslack.com. }
function RALChatHostIn(const AHost: string; const AHosts: StringRAL): Boolean;
{ Gets AUrl on AClient - a client nothing else uses at the same time, whose
  MaxRedirects and MaxResponseSize are set here - and returns a copy of the body,
  which the caller frees. The answer stops at AMaxSize bytes as it arrives (0 = the
  client's MaxResponseSize); up to MaxRedirects redirects are followed, each only to
  an address ACheck accepts (nil = any) and of the same scheme (or from http up to
  https), and AHeaders go only to the origin of AUrl. Raises when no answer came, the
  answer is not 200, it is too big or a redirect is refused. }
function RALChatDownload(AClient: TRALClient; const AUrl: StringRAL; AHeaders: TStrings;
  AMaxSize: Int64RAL; ACheck: TRALChatUrlCheck): TStream;
{ A new client like ALinked (engine, timeouts, certificate rule), or of AEngineType
  (empty = the first engine registered) when there is none; the caller frees it. }
function RALChatNewClient(ALinked: TRALClient; const AEngineType: string;
  const AChannelName: StringRAL): TRALClient;

implementation

uses
  RALFloatText;

{ ---- helpers ---- }

function RALChatJObj(AParent: TRALJSON; const AName: StringRAL): TRALJSONObject;
var
  vItem: TRALJSON;
begin
  Result := nil;
  if (AParent <> nil) and (AParent.Kind = rjkObject) then
  begin
    vItem := TRALJSONObject(AParent).Find(AName);
    if (vItem <> nil) and (vItem.Kind = rjkObject) then
      Result := TRALJSONObject(vItem);
  end;
end;

function RALChatJArr(AParent: TRALJSON; const AName: StringRAL): TRALJSONArray;
var
  vItem: TRALJSON;
begin
  Result := nil;
  if (AParent <> nil) and (AParent.Kind = rjkObject) then
  begin
    vItem := TRALJSONObject(AParent).Find(AName);
    if (vItem <> nil) and (vItem.Kind = rjkArray) then
      Result := TRALJSONArray(vItem);
  end;
end;

function RALChatJText(AValue: TRALJSON): StringRAL;
begin
  Result := '';
  if AValue = nil then
    Exit;
  case AValue.Kind of
    rjkString:
      Result := AValue.AsString;
    rjkNumber:
      Result := TRALJSONNumber(AValue).Value;
    rjkBoolean:
      if AValue.AsBoolean then
        Result := 'true'
      else
        Result := 'false';
  end;
end;

function RALChatJStr(AParent: TRALJSON; const AName: StringRAL): StringRAL;
begin
  Result := '';
  if (AParent <> nil) and (AParent.Kind = rjkObject) then
    Result := RALChatJText(TRALJSONObject(AParent).Find(AName));
end;

function RALChatJInt(AParent: TRALJSON; const AName: StringRAL; ADefault: Int64): Int64;
begin
  Result := StrToInt64Def(string(RALChatJStr(AParent, AName)), ADefault);
end;

function RALChatTryParse(const AText: StringRAL): TRALJSON;
begin
  try
    Result := TRALJSON.ParseJSON(AText);
  except
    Result := nil;
  end;
end;

function RALChatParseObject(const AText: StringRAL): TRALJSONObject;
var
  vRoot: TRALJSON;
begin
  Result := nil;
  vRoot := RALChatTryParse(AText);
  if vRoot = nil then
    Exit;
  if vRoot.Kind = rjkObject then
    Result := TRALJSONObject(vRoot)
  else
    vRoot.Free;
end;

function RALChatUrlEncode(const AText: StringRAL): StringRAL;
const
  cHex: array[0..15] of AnsiChar = '0123456789ABCDEF';
var
  vIdx, vOut: Integer;
  vByte: Byte;
begin
  Result := '';
  SetLength(Result, Length(AText) * 3);
  vOut := 0;
  for vIdx := 1 to Length(AText) do
  begin
    vByte := Byte(AText[vIdx]);
    if ((vByte >= Ord('0')) and (vByte <= Ord('9'))) or ((vByte >= Ord('A')) and (vByte <= Ord('Z'))) or
       ((vByte >= Ord('a')) and (vByte <= Ord('z'))) or (vByte = Ord('-')) or (vByte = Ord('_')) or
       (vByte = Ord('.')) or (vByte = Ord('~')) then
    begin
      Inc(vOut);
      Result[vOut] := AnsiChar(vByte);
    end
    else
    begin
      Inc(vOut);
      Result[vOut] := '%';
      Inc(vOut);
      Result[vOut] := cHex[vByte shr 4];
      Inc(vOut);
      Result[vOut] := cHex[vByte and 15];
    end;
  end;
  SetLength(Result, vOut);
end;

/// The value of a hexadecimal digit, or -1.
function HexVal(AChar: AnsiChar): Integer;
begin
  case AChar of
    '0'..'9': Result := Ord(AChar) - Ord('0');
    'a'..'f': Result := Ord(AChar) - Ord('a') + 10;
    'A'..'F': Result := Ord(AChar) - Ord('A') + 10;
  else
    Result := -1;
  end;
end;

function RALChatUrlDecode(const AText: StringRAL): StringRAL;
var
  vIdx, vOut: Integer;
  vHigh, vLow: Integer;
begin
  Result := '';
  SetLength(Result, Length(AText));
  vOut := 0;
  vIdx := 1;
  while vIdx <= Length(AText) do
  begin
    Inc(vOut);
    if AText[vIdx] = '+' then
      Result[vOut] := ' '
    else if (AText[vIdx] = '%') and (vIdx + 2 <= Length(AText)) then
    begin
      vHigh := HexVal(AText[vIdx + 1]);
      vLow := HexVal(AText[vIdx + 2]);
      if (vHigh >= 0) and (vLow >= 0) then
      begin
        Result[vOut] := AnsiChar(vHigh * 16 + vLow);
        Inc(vIdx, 2);
      end
      else
        Result[vOut] := '%';
    end
    else
      Result[vOut] := AText[vIdx];
    Inc(vIdx);
  end;
  SetLength(Result, vOut);
end;

function RALChatHexToBytes(const AText: StringRAL): TBytes;
var
  vIdx, vHigh, vLow: Integer;
begin
  Result := nil;
  if (AText = '') or Odd(Length(AText)) then
    Exit;
  SetLength(Result, Length(AText) div 2);
  for vIdx := 0 to High(Result) do
  begin
    vHigh := HexVal(AText[vIdx * 2 + 1]);
    vLow := HexVal(AText[vIdx * 2 + 2]);
    if (vHigh < 0) or (vLow < 0) then
    begin
      Result := nil;
      Exit;
    end;
    Result[vIdx] := Byte(vHigh * 16 + vLow);
  end;
end;

function RALChatSecondsToMs(const AText: StringRAL): Int64RAL;
var
  vValue: Double;
  vCode: Integer;
begin
  Result := 0;
  if AText = '' then
    Exit;
  vCode := 0;
  if RALParseDouble(AText, vValue) <> rdpNumber then
    Val(string(Trim(string(AText))), vValue, vCode);
  if (vCode = 0) and (vValue > 0) then
    Result := Round(vValue * 1000);
end;

{ ---- TRALChatHttp ---- }

constructor TRALChatHttp.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
end;

destructor TRALChatHttp.Destroy;
begin
  FOwnClient.Free;
  FLock.Free;
  inherited Destroy;
end;

function TRALChatHttp.Acquire: TRALClient;
begin
  Result := FClient;
  if Result <> nil then
    Exit;
  FLock.Enter;
  try
    if FOwnClient = nil then
    begin
      FOwnClient := NewClient;
      FOwnClient.RequestTimeout := 30000;
    end;
    Result := FOwnClient;
  finally
    FLock.Leave;
  end;
end;

function TRALChatHttp.NewClient: TRALClient;
begin
  Result := RALChatNewClient(FClient, FEngineType, FChannelName);
end;

procedure TRALChatHttp.Call(AMethod: TRALMethod; const AUrl: StringRAL; AHeaders: TStrings;
  const ABody, AContentType: StringRAL; AFields: TRALJSONObject; const AFileField: StringRAL;
  AMedia: TRALChatMedia; out AReply: TRALChatHttpReply);
var
  vClient: TRALClient;
  vResponse: TRALResponse;
  vStream: TStream;
  vParam: TRALParam;
  vIdx: Integer;
  vItem: TRALJSON;
begin
  AReply.Failed := True;
  AReply.Status := 0;
  AReply.Text := '';
  AReply.RetryAfterMs := 0;
  AReply.Failure := '';
  vResponse := nil;
  vStream := nil;
  try
    try
      // the request is this thread's own: calls of other threads run at the same time
      vClient := Acquire;
      vClient.Request.Clear;
      if AHeaders <> nil then
        for vIdx := 0 to AHeaders.Count - 1 do
          vClient.Request.AddHeader(StringRAL(AHeaders.Names[vIdx]),
            StringRAL(AHeaders.ValueFromIndex[vIdx]));
      if AFileField <> '' then
      begin
        if AFields <> nil then
          for vIdx := 0 to AFields.Count - 1 do
          begin
            vItem := AFields.Items[vIdx];
            if vItem.Kind in [rjkString, rjkNumber, rjkBoolean] then
              vClient.Request.AddField(AFields.Names[vIdx], RALChatJText(vItem))
            else
              vClient.Request.AddField(AFields.Names[vIdx], vItem.ToJSON);
          end;
        vStream := AMedia.Open;
        vParam := vClient.Request.Params.AddParam(AFileField, vStream, rpkBODY);
        vParam.FileName := AMedia.FileName;
        if AMedia.MimeType <> '' then
          vParam.ContentType := AMedia.MimeType
        else
          vParam.ContentType := 'application/octet-stream';
      end
      else if ABody <> '' then
        vClient.Request.AddBody(ABody, AContentType);
      vClient.Execute(AUrl, AMethod, vResponse);
      AReply.Failed := False;
      AReply.Status := vResponse.StatusCode;
      AReply.Text := vResponse.ResponseText;
      AReply.RetryAfterMs := RALChatSecondsToMs(vResponse.GetHeader('Retry-After'));
    except
      on E: Exception do
      begin
        AReply.Failed := True;
        AReply.Failure := StringRAL(E.ClassName + ': ' + E.Message);
      end;
    end;
  finally
    vStream.Free;
    vResponse.Free;
  end;
end;

function TRALChatHttp.Download(const AUrl: StringRAL; AHeaders: TStrings;
  AMaxSize: Int64RAL; ACheck: TRALChatUrlCheck): TStream;
var
  vClient: TRALClient;
begin
  vClient := NewClient;
  try
    // the time out the channel's own client has
    if FClient = nil then
      vClient.RequestTimeout := 30000;
    Result := RALChatDownload(vClient, AUrl, AHeaders, AMaxSize, ACheck);
  finally
    vClient.Free;
  end;
end;

function RALChatNewClient(ALinked: TRALClient; const AEngineType: string;
  const AChannelName: StringRAL): TRALClient;
var
  vList: TStringList;
begin
  Result := TRALClient.Create(nil);
  try
    if ALinked <> nil then
    begin
      Result.EngineType := ALinked.EngineType;
      Result.ConnectTimeout := ALinked.ConnectTimeout;
      Result.RequestTimeout := ALinked.RequestTimeout;
      Result.SSL := ALinked.SSL;
      Result.OnValidateServerCert := ALinked.OnValidateServerCert;
    end
    else if AEngineType <> '' then
      Result.EngineType := AEngineType
    else
    begin
      vList := TStringList.Create;
      try
        GetEngineList(vList);
        if vList.Count = 0 then
          raise ERALChatError.CreateFmt(emChatHttpNoClient, [string(AChannelName)]);
        Result.EngineType := vList.Names[0];
        if Result.EngineType = '' then
          Result.EngineType := vList[0];
      finally
        vList.Free;
      end;
    end;
    Result.KeepCookies := False;
  except
    Result.Free;
    raise;
  end;
end;

/// The scheme of AUrl in lower case ('https'); empty when it has no '://'.
function SchemeOf(const AUrl: StringRAL): string;
var
  vPos: Integer;
begin
  vPos := Pos('://', string(AUrl));
  Result := LowerCase(Copy(string(AUrl), 1, vPos - 1));
end;

{ The absolute address ALocation (absolute, scheme-relative or a path) names from
  ABase, an absolute address; empty when it cannot be read. }
function ResolveLocation(const ABase, ALocation: StringRAL): StringRAL;
var
  vLoc: StringRAL;
  vScheme, vColon, vIdx: Integer;
begin
  Result := '';
  vLoc := StringRAL(Trim(string(ALocation)));
  // a backslash is read as a slash by some, and hides the host from the check
  if (vLoc = '') or (Pos('\', string(vLoc)) > 0) then
    Exit;
  vScheme := Pos('://', string(ABase));
  if vScheme = 0 then
    Exit;
  // a scheme is the text before the first colon, when no '/', '?' or '#' comes first
  vColon := 0;
  for vIdx := 1 to Length(vLoc) do
    if vLoc[vIdx] = ':' then
    begin
      vColon := vIdx;
      Break;
    end
    else if CharInSet(vLoc[vIdx], ['/', '?', '#']) then
      Break;
  if vColon > 1 then
    Result := vLoc
  else if Copy(vLoc, 1, 2) = '//' then
    Result := Copy(ABase, 1, vScheme) + vLoc
  else
  begin
    // the origin of the base, then its folder for a relative path
    vIdx := vScheme + 3;
    while (vIdx <= Length(ABase)) and not CharInSet(ABase[vIdx], ['/', '?', '#']) do
      Inc(vIdx);
    if vLoc[1] = '/' then
      Result := Copy(ABase, 1, vIdx - 1) + vLoc
    else
    begin
      vColon := vIdx - 1;
      while (vIdx <= Length(ABase)) and not CharInSet(ABase[vIdx], ['?', '#']) do
      begin
        if ABase[vIdx] = '/' then
          vColon := vIdx;
        Inc(vIdx);
      end;
      Result := Copy(ABase, 1, vColon);
      if (Result = '') or (Result[Length(Result)] <> '/') then
        Result := Result + '/';
      Result := Result + vLoc;
    end;
  end;
end;

function RALChatDownload(AClient: TRALClient; const AUrl: StringRAL; AHeaders: TStrings;
  AMaxSize: Int64RAL; ACheck: TRALChatUrlCheck): TStream;
var
  vResponse: TRALResponse;
  vData: TStream;
  vUrl, vNext: StringRAL;
  vHops, vIdx: Integer;
  vSend: Boolean;
  vScheme: string;
begin
  Result := nil;
  vHops := AClient.MaxRedirects;
  // every hop is judged here, and the engine stops reading at the limit
  AClient.MaxRedirects := 0;
  if AMaxSize > 0 then
    AClient.MaxResponseSize := AMaxSize;
  vUrl := AUrl;
  vSend := True;
  repeat
    AClient.Request.Clear;
    if vSend and (AHeaders <> nil) then
      for vIdx := 0 to AHeaders.Count - 1 do
        AClient.Request.AddHeader(StringRAL(AHeaders.Names[vIdx]),
          StringRAL(AHeaders.ValueFromIndex[vIdx]));
    vResponse := nil;
    AClient.Get(vUrl, vResponse);
    try
      // no answer, or one past MaxResponseSize: the client says which
      if vResponse.ErrorCode <> 0 then
        raise ERALChatError.Create(string(vResponse.ResponseText));
      case vResponse.StatusCode of
        301, 302, 303, 307, 308:
        begin
          if vHops <= 0 then
            raise ERALChatError.CreateFmt(emChatHttpStatus, [vResponse.StatusCode]);
          vNext := ResolveLocation(vUrl, vResponse.GetHeader('Location'));
          // the scheme stays, or goes up from http to https: never down, never elsewhere
          vScheme := SchemeOf(vNext);
          if (vScheme = '') or
             ((vScheme <> SchemeOf(vUrl)) and ((vScheme <> 'https') or (SchemeOf(vUrl) <> 'http'))) or
             (Assigned(ACheck) and not ACheck(vNext)) then
            raise ERALChatError.CreateFmt(emChatHttpRedirect, [RALChatUrlHost(vNext)]);
          // the credentials were for the first origin only
          vSend := vSend and TRALClientHTTP.SameOrigin(vUrl, vNext);
          vUrl := vNext;
          Dec(vHops);
        end;
        200:
        begin
          // the body decoded may be larger than what came
          vData := vResponse.ResponseStream;
          if (vData <> nil) and (AMaxSize > 0) and (vData.Size > AMaxSize) then
            raise ERALChatError.CreateFmt(emChatHttpTooBig, [AMaxSize]);
          Result := TMemoryStream.Create;
          try
            if vData <> nil then
            begin
              vData.Position := 0;
              Result.CopyFrom(vData, 0);
            end;
            Result.Position := 0;
          except
            FreeAndNil(Result);
            raise;
          end;
        end;
      else
        raise ERALChatError.CreateFmt(emChatHttpStatus, [vResponse.StatusCode]);
      end;
    finally
      vResponse.Free;
    end;
  until Result <> nil;
end;

function RALChatUrlHost(const AUrl: StringRAL): string;
var
  vPos: Integer;
begin
  Result := LowerCase(string(AUrl));
  vPos := Pos('://', Result);
  if vPos > 0 then
    Delete(Result, 1, vPos + 2);
  vPos := 1;
  while (vPos <= Length(Result)) and not CharInSet(Result[vPos], ['/', '?', '#']) do
    Inc(vPos);
  Result := Copy(Result, 1, vPos - 1);
  if (Pos('@', Result) > 0) or (Pos('\', Result) > 0) then
  begin
    Result := '';
    Exit;
  end;
  if (Result <> '') and (Result[1] = '[') then
  begin
    // an IPv6 literal keeps its colons
    vPos := Pos(']', Result);
    if vPos > 0 then
      Result := Copy(Result, 1, vPos);
    Exit;
  end;
  vPos := Pos(':', Result);
  if vPos > 0 then
    Result := Copy(Result, 1, vPos - 1);
end;

function RALChatHostIn(const AHost: string; const AHosts: StringRAL): Boolean;
var
  vList: TStringList;
  vIdx: Integer;
  vEntry: string;
begin
  Result := False;
  if AHost = '' then
    Exit;
  vList := TStringList.Create;
  try
    vList.CommaText := string(AHosts);
    for vIdx := 0 to vList.Count - 1 do
    begin
      vEntry := LowerCase(Trim(vList[vIdx]));
      if (vEntry <> '') and (vEntry[1] = '.') then
        Delete(vEntry, 1, 1);
      Result := (vEntry <> '') and ((AHost = vEntry) or
        ((Length(AHost) > Length(vEntry)) and
         (Copy(AHost, Length(AHost) - Length(vEntry), MaxInt) = '.' + vEntry)));
      if Result then
        Exit;
    end;
  finally
    vList.Free;
  end;
end;

end.
