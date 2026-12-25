{ RALMigRDWJSON - written by the PascalRAL migrator.

  REST DataWare sends a file as JSON text, with its TJSONValue: the bytes go in
  base64 in the field TAGJSON. This unit reads and writes that same text, so the
  server and the client of your project keep understanding each other, even when
  only one of them was migrated.

  RDWSendEvent is the SendEvent of the client events: it calls the event of the server
  and puts what went wrong in a variable, where the RAL client raises an exception.

  RDWParam reads an answered param by name: an event with one output answers it as
  the whole body, without a name, and one with several as a form.

  With RAL on both sides there is a shorter way: AResponse.ResponseStream on the
  server and the stream of the response on the client, with no base64. }
unit RALMigRDWJSON;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, RALParams, RALResponse, RALTypes, RALClient;

type
  /// A file or another stream inside a JSON text, as RDW sends it: an object with
  /// the content in base64 in the member TAGJSON. Reads and writes that same text.
  TRALMigRDWValue = class
  private
    FData: TMemoryStream;
  public
    constructor Create;
    destructor Destroy; override;
    /// Takes the content of AStream, from its start.
    procedure LoadFromStream(AStream: TStream; AEncode: Boolean = True);
    /// Takes the content of a text made by ToJSON (here or in RDW).
    procedure LoadFromJSON(const AText: string);
    /// Writes the content into AStream and rewinds it.
    procedure SaveToStream(AStream: TStream);
    /// The text that carries the content.
    function ToJSON: string;
  end;

{ Calls the event AEvent of the server with the params of AClient.Request. AResponse is
  freed first; AError is '' when the event ran, and the result says the same. }
function RDWSendEvent(AClient: TRALClient; const AEvent: string; var AResponse: TRALResponse;
  out AError: string; AMethod: TRALMethod = amPOST): Boolean; overload;
/// The same, with the text of the answer in ANative.
function RDWSendEvent(AClient: TRALClient; const AEvent: string; var AResponse: TRALResponse;
  out AError, ANative: string; AMethod: TRALMethod = amPOST): Boolean; overload;
/// Calls the event and does not wait for the answer.
procedure RDWSendEventAsync(AClient: TRALClient; const AEvent: string; AMethod: TRALMethod = amPOST);

/// The param AName of AResponse, or its whole body when that is the only param of the
/// answer; an empty param when there is neither, as the params RDW declares.
function RDWParam(AResponse: TRALResponse; const AName: string): TRALParam;

/// The error message of an event: '' when AResponse is a success.
function RDWError(AResponse: TRALResponse): string;

/// Adds a header to an answer, from the text 'name=value'.
procedure RDWAddHeader(AResponse: TRALResponse; const ALine: string);

/// Adds a line to the text of an answer, as Add of the string list of the event did.
procedure RDWAddLine(AResponse: TRALResponse; const ALine: string);

/// The date of a param, in ISO 8601 as the migrated code sends it or in the format of
/// this machine; 0 when it holds no date.
function RDWDateTime(AParam: TRALParam): TDateTime;

/// Writes the value of a param into AStream, creating it when it is nil, and rewinds it.
/// Without the param AStream is left as it is, as RDW does.
procedure RDWSaveToStream(AParam: TRALParam; var AStream: TStream); overload;
procedure RDWSaveToStream(AParam: TRALParam; var AStream: TMemoryStream); overload;
procedure RDWSaveToStream(AParam: TRALParam; var AStream: TStringStream); overload;

implementation

uses
  RALBase64, RALJson, RALResponsePages, RALTools;

const
  /// The server says the name of its only param here: a lone body has none.
  cParamHeader = 'X-RDW-Param';

var
  /// What an answer without the param gives: it is only read.
  GEmpty: TRALParam;

{ A lone body param goes without its name, and the event asks for it by name: a text goes
  as a form field, and anything else in the company of another param. GET and DELETE have
  no body: their params go in the URL }
procedure NameParams(AClient: TRALClient; AMethod: TRALMethod; AMoved: TList);
var
  vInt: Integer;
  vParam: TRALParam;
  vKind: TRALParamKind;
begin
  vParam := nil;
  if AMethod in [amGET, amDELETE] then
    vKind := rpkQUERY
  else
  begin
    if AClient.Request.Params.Count(rpkBODY) <> 1 then
      Exit;
    vKind := rpkFIELD;
  end;
  for vInt := 0 to AClient.Request.Params.Count - 1 do
    if AClient.Request.Params.Index[vInt].Kind = rpkBODY then
    begin
      vParam := AClient.Request.Params.Index[vInt];
      if (vKind = rpkFIELD) and not vParam.IsText then
        Break;
      vParam.Kind := vKind;
      AMoved.Add(vParam);
      vParam := nil;
    end;
  if vParam <> nil then
    AClient.Request.Params.AddParam('rdw', '1', rpkBODY);
end;

{ The kinds back: the next call clears the body params }
procedure RestoreParams(AMoved: TList);
var
  vInt: Integer;
begin
  for vInt := 0 to AMoved.Count - 1 do
    TRALParam(AMoved[vInt]).Kind := rpkBODY;
end;

function RDWSendEvent(AClient: TRALClient; const AEvent: string; var AResponse: TRALResponse;
  out AError: string; AMethod: TRALMethod): Boolean;
var
  vMoved: TList;
begin
  AError := '';
  FreeAndNil(AResponse);
  vMoved := TList.Create;
  try
    NameParams(AClient, AMethod, vMoved);
    try
      case AMethod of
        amGET: AClient.Get(StringRAL(AEvent), AResponse);
        amPUT: AClient.Put(StringRAL(AEvent), AResponse);
        amPATCH: AClient.Patch(StringRAL(AEvent), AResponse);
        amDELETE: AClient.Delete(StringRAL(AEvent), AResponse);
      else
        AClient.Post(StringRAL(AEvent), AResponse);
      end;
      AError := RDWError(AResponse);
    except
      on E: Exception do
        AError := E.Message;
    end;
  finally
    RestoreParams(vMoved);
    vMoved.Free;
  end;
  Result := AError = '';
end;

function RDWSendEvent(AClient: TRALClient; const AEvent: string; var AResponse: TRALResponse;
  out AError, ANative: string; AMethod: TRALMethod): Boolean;
begin
  Result := RDWSendEvent(AClient, AEvent, AResponse, AError, AMethod);
  ANative := '';
  if AResponse = nil then
    Exit;
  // an answer with params too brings the text of the result in one of them
  if AResponse.Params.Get['undefined'] <> nil then
    ANative := string(AResponse.Params.Get['undefined'].AsString)
  else
    ANative := string(AResponse.ResponseText);
end;

procedure RDWSendEventAsync(AClient: TRALClient; const AEvent: string; AMethod: TRALMethod);
var
  vMoved: TList;
begin
  vMoved := TList.Create;
  try
    NameParams(AClient, AMethod, vMoved);
    case AMethod of
      amGET: AClient.Get(StringRAL(AEvent));
      amPUT: AClient.Put(StringRAL(AEvent));
      amPATCH: AClient.Patch(StringRAL(AEvent));
      amDELETE: AClient.Delete(StringRAL(AEvent));
    else
      AClient.Post(StringRAL(AEvent));
    end;
  finally
    RestoreParams(vMoved);
    vMoved.Free;
  end;
end;

function RDWParam(AResponse: TRALResponse; const AName: string): TRALParam;
var
  vName: TRALParam;
begin
  Result := nil;
  if AResponse <> nil then
  begin
    Result := AResponse.Params.Get[StringRAL(AName)];
    if (Result = nil) and (AResponse.StatusCode >= 200) and (AResponse.StatusCode < 300) then
    begin
      vName := AResponse.Params.GetKind[cParamHeader, rpkHEADER];
      if (vName = nil) or SameText(string(vName.AsString), AName) then
        Result := AResponse.Body;
    end;
  end;
  if Result = nil then
    Result := GEmpty;
end;

function RDWError(AResponse: TRALResponse): string;
begin
  Result := '';
  if AResponse = nil then
    Result := 'connection failed'
  else if AResponse.TransportError <> rteNone then
    Result := 'connection failed (' + IntToStr(Ord(AResponse.TransportError)) + ')'
  else if (AResponse.StatusCode < 200) or (AResponse.StatusCode >= 300) then
  begin
    Result := string(AResponse.ResponseText);
    // the page of an error is not a message
    if (Trim(Result) = '') or (Pos('<', Trim(Result)) = 1) then
      Result := 'HTTP/1.1 ' + IntToStr(AResponse.StatusCode) + ' ' + string(RALHTTPReason(AResponse.StatusCode))
    else
      Result := IntToStr(AResponse.StatusCode) + ' ' + Result;
  end;
end;

procedure RDWAddHeader(AResponse: TRALResponse; const ALine: string);
var
  vPos: Integer;
begin
  vPos := Pos('=', ALine);
  if vPos > 1 then
    AResponse.Params.AddParam(StringRAL(Copy(ALine, 1, vPos - 1)),
      StringRAL(Copy(ALine, vPos + 1, MaxInt)), rpkHEADER);
end;

procedure RDWAddLine(AResponse: TRALResponse; const ALine: string);
var
  vText: string;
begin
  vText := string(AResponse.ResponseText);
  // Text := 'a' of the list left a complete line behind
  if (vText <> '') and (vText[Length(vText)] <> #10) then
    vText := vText + sLineBreak;
  AResponse.ResponseText := StringRAL(vText + ALine + sLineBreak);
end;

function RDWDateTime(AParam: TRALParam): TDateTime;
begin
  if (AParam = nil) or not RALTryISO8601ToDateTime(AParam.AsString, Result) then
    Result := AParam.AsDateTime;
end;

procedure RDWSaveToStream(AParam: TRALParam; var AStream: TStream);
begin
  if AParam = nil then
    Exit;
  if AStream = nil then
    AStream := TMemoryStream.Create;
  AParam.SaveToStream(AStream);
  AStream.Position := 0;
end;

procedure RDWSaveToStream(AParam: TRALParam; var AStream: TMemoryStream);
begin
  if AStream = nil then
    AStream := TMemoryStream.Create;
  RDWSaveToStream(AParam, TStream(AStream));
end;

procedure RDWSaveToStream(AParam: TRALParam; var AStream: TStringStream);
begin
  if AStream = nil then
    AStream := TStringStream.Create('');
  RDWSaveToStream(AParam, TStream(AStream));
end;

{ TRALMigRDWValue }

constructor TRALMigRDWValue.Create;
begin
  inherited Create;
  FData := TMemoryStream.Create;
end;

destructor TRALMigRDWValue.Destroy;
begin
  FreeAndNil(FData);
  inherited;
end;

procedure TRALMigRDWValue.LoadFromStream(AStream: TStream; AEncode: Boolean);
begin
  FData.Clear;
  if (AStream <> nil) and (AStream.Size > 0) then
  begin
    AStream.Position := 0;
    FData.CopyFrom(AStream, AStream.Size);
  end;
end;

procedure TRALMigRDWValue.LoadFromJSON(const AText: string);
var
  vJson, vValue: TRALJSON;
  vBytes: TStream;
begin
  FData.Clear;
  vJson := TRALJSON.ParseJSON(StringRAL(AText));
  if vJson = nil then
    raise Exception.Create('RALMigRDWJSON: the text is not JSON');
  try
    vValue := nil;
    if vJson.Kind = rjkObject then
      vValue := vJson.AsObject.Find('TAGJSON');
    if vValue = nil then
      raise Exception.Create('RALMigRDWJSON: the JSON text has no TAGJSON');
    vBytes := TRALBase64.DecodeAsStream(vValue.AsString);
    try
      if (vBytes <> nil) and (vBytes.Size > 0) then
      begin
        vBytes.Position := 0;
        FData.CopyFrom(vBytes, vBytes.Size);
      end;
    finally
      FreeAndNil(vBytes);
    end;
  finally
    FreeAndNil(vJson);
  end;
end;

procedure TRALMigRDWValue.SaveToStream(AStream: TStream);
begin
  AStream.Size := 0;
  FData.Position := 0;
  if FData.Size > 0 then
    AStream.CopyFrom(FData, FData.Size);
  AStream.Position := 0;
end;

function TRALMigRDWValue.ToJSON: string;
begin
  FData.Position := 0;
  Result := '{"ObjectType":"toObject", "Direction":"odINOUT", "Encoded":"true", ' +
    '"ValueType":"ovBlob", "TAGJSON":"' + string(TRALBase64.Encode(FData)) + '"}';
end;

initialization
  GEmpty := TRALParam.Create;

finalization
  FreeAndNil(GEmpty);

end.
