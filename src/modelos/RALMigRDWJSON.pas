{ RALMigRDWJSON - written by the PascalRAL migrator.

  REST DataWare sends a file as JSON text, with its TJSONValue: the bytes go in
  base64 in the field TAGJSON. This unit reads and writes that same text, so the
  server and the client of your project keep understanding each other, even when
  only one of them was migrated.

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
  Classes, SysUtils, RALParams, RALResponse;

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

/// The param AName of AResponse, or its whole body when the answer has only one param;
/// nil when there is neither.
function RDWParam(AResponse: TRALResponse; const AName: string): TRALParam;

/// The error message of an event: '' when AResponse is a success.
function RDWError(AResponse: TRALResponse): string;

/// The date of a param, in ISO 8601 as the migrated code sends it or in the format of
/// this machine; 0 when it holds no date.
function RDWDateTime(AParam: TRALParam): TDateTime;

implementation

uses
  RALTypes, RALBase64, RALJson, RALResponsePages, RALTools;

function RDWParam(AResponse: TRALResponse; const AName: string): TRALParam;
begin
  Result := AResponse.Params.Get[StringRAL(AName)];
  if (Result = nil) and (AResponse.StatusCode >= 200) and (AResponse.StatusCode < 300) then
    Result := AResponse.Body;
end;

function RDWError(AResponse: TRALResponse): string;
begin
  Result := '';
  if AResponse.TransportError <> rteNone then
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

function RDWDateTime(AParam: TRALParam): TDateTime;
begin
  if (AParam = nil) or not RALTryISO8601ToDateTime(AParam.AsString, Result) then
    Result := AParam.AsDateTime;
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

end.
