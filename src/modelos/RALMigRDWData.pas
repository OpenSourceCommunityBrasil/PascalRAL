{ RALMigRDWData - written by the PascalRAL migrator.

  REST DataWare turns a dataset into JSON text with its TJSONValue
  (LoadFromDataset and ToJSON). This unit writes that same text, so whoever reads
  the answers of your events today keeps reading them:
    - jmPureJSON: an array of objects, one for each record;
    - jmDataware: RDW's own document, with the fields and the lines.

  For something new, RAL has TRALStorageJSON_RAW (the same array of objects) and
  TRALDBModule with the RAL datasets, which bring the whole dataset to the client. }
unit RALMigRDWData;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, DB;

type
  /// How the text is written.
  TRALMigRDWJsonMode = (jmDataware, jmPureJSON, jmUndefined);

const
  dmDataware = jmDataware;
  dmRAW = jmPureJSON;

type
  /// The records of a dataset as the JSON text of RDW's TJSONValue.
  TRALMigRDWDataValue = class
  private
    FAsWritten: string;
    FEncoded: Boolean;
    FJsonMode: TRALMigRDWJsonMode;
    FName: string;
    FText: string;
    function FieldHeader(AField: TField): string;
    function FieldValue(AField: TField; const ADateFormat, ADecimalSeparator: string): string;
  protected
    /// A date when no format was asked for.
    function PlainDate(ADate: TDateTime): string; virtual;
    /// The name of the records in jmPureJSON.
    function PureName: string; virtual;
  public
    { Reads every record of ADataSet, opening it when it is closed, and leaves it at
      the first one. AName is the name the records get in the text; AEncoded sends
      the strings in base64; without ADateFormat a date is a count of milliseconds;
      ADecimalSeparator other than '.' writes the numbers with decimals as text. }
    procedure LoadFromDataset(const AName: string; ADataSet: TDataSet; AEncoded: Boolean = True;
      AMode: TRALMigRDWJsonMode = jmDataware; const ADateFormat: string = '';
      const ADecimalSeparator: string = ''; ATyped: Boolean = False; ALowerCase: Boolean = False);
    /// The text of the last LoadFromDataset.
    function ToJSON: string;
    property JsonMode: TRALMigRDWJsonMode read FJsonMode write FJsonMode;
    property DataMode: TRALMigRDWJsonMode read FJsonMode write FJsonMode;
  end;

  { The same for the text of RDW 2.1 (TRESTDWJSONValue): without ADateFormat a date
    is a count of seconds since 1970, and the name keeps its capital letters in
    jmPureJSON. }
  TRALMigRDW21DataValue = class(TRALMigRDWDataValue)
  protected
    function PlainDate(ADate: TDateTime): string; override;
    function PureName: string; override;
  end;

{ How the event that is running answers, as set in the event: jmPureJSON or
  jmDataware. }
function RDWJsonMode: TRALMigRDWJsonMode;

implementation

uses
  DateUtils, TypInfo, RALBase64, RALTypes, RALMigRDW;

function RDWJsonMode: TRALMigRDWJsonMode;
begin
  if RALMigRDWPureJSON then
    Result := jmPureJSON
  else
    Result := jmDataware;
end;

{ AFormat without the parts of the date (AKeepTime) or of the time; '' when
  nothing is left }
function PartOfFormat(const AFormat: string; AKeepTime: Boolean): string;
var
  vPos: Integer;
begin
  Result := AFormat;
  vPos := Pos('h', LowerCase(AFormat));
  if vPos = 0 then
  begin
    if AKeepTime then
      Result := '';
  end
  else if AKeepTime then
    Result := Trim(Copy(AFormat, vPos, MaxInt))
  else
    Result := Trim(Copy(AFormat, 1, vPos - 1));
end;

function EscapeText(const AText: string): string;
var
  vInt: Integer;
begin
  Result := '';
  for vInt := 1 to Length(AText) do
    case AText[vInt] of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #8: Result := Result + '\b';
      #9: Result := Result + '\t';
      #10: Result := Result + '\n';
      #12: Result := Result + '\f';
      #13: Result := Result + '\r';
    else
      if AText[vInt] < ' ' then
        Result := Result + '\u' + IntToHex(Ord(AText[vInt]), 4)
      else
        Result := Result + AText[vInt];
    end;
end;

{ TRALMigRDWDataValue }

function TRALMigRDWDataValue.FieldHeader(AField: TField): string;
const
  CYes: array[Boolean] of Char = ('N', 'S');
var
  vSize, vPrecision: Integer;
  vType: string;
  vAuto: Boolean;
begin
  vSize := AField.Size;
  vPrecision := 0;
  if AField is TBCDField then
  begin
    vSize := TBCDField(AField).Precision;
    vPrecision := AField.Size;
  end
  else if AField is TFMTBCDField then
  begin
    vSize := TFMTBCDField(AField).Precision;
    vPrecision := AField.Size;
  end
  else if AField is TFloatField then
  begin
    vSize := TFloatField(AField).Precision;
    vPrecision := 0;
  end;
  if AField.DataType = ftWideString then
    vType := 'ftString'
  else
    vType := GetEnumName(TypeInfo(TFieldType), Ord(AField.DataType));
  vAuto := AField.DataType = ftAutoInc;
  {$IFNDEF FPC}
  if AField.AutoGenerateValue = arAutoInc then
    vAuto := True;
  {$ENDIF}
  Result := Format('{"Field":"%s", "Type":"%s", "Primary":"%s", "Required":"%s", "Size":%d, ' +
    '"Precision":%d, "ReadOnly":"%s", "Autogeneration":"%s"}',
    [AField.FieldName, vType, CYes[pfInKey in AField.ProviderFlags], CYes[AField.Required],
     vSize, vPrecision, CYes[not AField.CanModify], CYes[vAuto]]);
end;

function TRALMigRDWDataValue.FieldValue(AField: TField; const ADateFormat,
  ADecimalSeparator: string): string;
var
  vFormat: string;
  vStream: TMemoryStream;
begin
  if AField.IsNull then
  begin
    Result := 'null';
    Exit;
  end;
  if AField is TBlobField then
  begin
    if AField.DataType in [ftMemo, ftFmtMemo{$IFDEF FPC}, ftWideMemo{$ELSE}, ftWideMemo{$ENDIF}] then
    begin
      if FEncoded or (FJsonMode <> jmPureJSON) then
        Result := '"' + string(TRALBase64.Encode(StringRAL(AField.AsString))) + '"'
      else
        Result := '"' + EscapeText(AField.AsString) + '"';
      Exit;
    end;
    vStream := TMemoryStream.Create;
    try
      TBlobField(AField).SaveToStream(vStream);
      vStream.Position := 0;
      Result := '"' + string(TRALBase64.Encode(vStream)) + '"';
    finally
      FreeAndNil(vStream);
    end;
    Exit;
  end;
  if (AField is TBCDField) or (AField is TFMTBCDField) or (AField is TFloatField)
     {$IFNDEF FPC} or (AField is TExtendedField) or (AField is TSingleField) {$ENDIF} then
  begin
    Result := FloatToStr(AField.AsFloat);
    Result := StringReplace(Result, {$IFDEF FPC}DefaultFormatSettings{$ELSE}FormatSettings{$ENDIF}.DecimalSeparator,
      '.', []);
    if FJsonMode <> jmPureJSON then
      Result := '"' + StringReplace(Result, '.', 'D', []) + '"'
    else if (ADecimalSeparator <> '') and (ADecimalSeparator <> '.') then
      Result := '"' + StringReplace(Result, '.', ADecimalSeparator, []) + '"';
  end
  else if AField is TBooleanField then
  begin
    if AField.AsBoolean then
      Result := 'true'
    else
      Result := 'false';
  end
  else if (AField is TNumericField) then
    Result := AField.AsString
  else if AField.DataType in [ftDate, ftTime, ftDateTime, ftTimeStamp] then
  begin
    vFormat := ADateFormat;
    if AField.DataType = ftTime then
      vFormat := PartOfFormat(ADateFormat, True)
    else if AField.DataType = ftDate then
      vFormat := PartOfFormat(ADateFormat, False);
    if vFormat <> '' then
      Result := '"' + FormatDateTime(vFormat, AField.AsDateTime) + '"'
    else
      Result := '"' + PlainDate(AField.AsDateTime) + '"';
  end
  else if FEncoded and (AField is TStringField) then
    Result := '"' + string(TRALBase64.Encode(StringRAL(AField.AsString))) + '"'
  else
    Result := '"' + EscapeText(AField.AsString) + '"';
end;

procedure TRALMigRDWDataValue.LoadFromDataset(const AName: string; ADataSet: TDataSet;
  AEncoded: Boolean; AMode: TRALMigRDWJsonMode; const ADateFormat, ADecimalSeparator: string;
  ATyped, ALowerCase: Boolean);
var
  vText: TStringStream;
  vInt, vLine: Integer;
  vName, vDecimal: string;
begin
  FEncoded := AEncoded;
  FJsonMode := AMode;
  FAsWritten := AName;
  FName := LowerCase(Trim(AName));
  if (FName = '') and (AMode <> jmPureJSON) then
    FName := 'rdwtable';
  vDecimal := ADecimalSeparator;
  if ATyped then
    vDecimal := '.';
  vText := TStringStream.Create(''{$IFNDEF FPC}, TEncoding.Unicode{$ENDIF});
  ADataSet.DisableControls;
  try
    if not ADataSet.Active then
      ADataSet.Open;
    if AMode = jmPureJSON then
      vText.WriteString('[')
    else
    begin
      vText.WriteString('{"fields":[');
      for vInt := 0 to ADataSet.Fields.Count - 1 do
      begin
        if vInt > 0 then
          vText.WriteString(', ');
        if ALowerCase then
          vText.WriteString(LowerCase(FieldHeader(ADataSet.Fields[vInt])))
        else
          vText.WriteString(FieldHeader(ADataSet.Fields[vInt]));
      end;
      vText.WriteString('], "buildside":"' + {$IFDEF FPC}'L'{$ELSE}'D'{$ENDIF} + '"}, {"lines":[');
    end;
    ADataSet.First;
    vLine := 0;
    while not ADataSet.Eof do
    begin
      if vLine > 0 then
        vText.WriteString(', ');
      if AMode = jmPureJSON then
        vText.WriteString('{')
      else
        vText.WriteString('{"line' + IntToStr(vLine) + '":[');
      for vInt := 0 to ADataSet.Fields.Count - 1 do
      begin
        if vInt > 0 then
          vText.WriteString(', ');
        if AMode = jmPureJSON then
        begin
          vName := ADataSet.Fields[vInt].FieldName;
          if ALowerCase then
            vName := LowerCase(vName);
          vText.WriteString('"' + vName + '": ');
        end;
        vText.WriteString(FieldValue(ADataSet.Fields[vInt], ADateFormat, vDecimal));
      end;
      if AMode = jmPureJSON then
        vText.WriteString('}')
      else
        vText.WriteString(']}');
      Inc(vLine);
      ADataSet.Next;
    end;
    ADataSet.First;
    if AMode = jmPureJSON then
      vText.WriteString(']')
    else
      vText.WriteString(']}');
    FText := vText.DataString;
  finally
    ADataSet.EnableControls;
    FreeAndNil(vText);
  end;
end;

function TRALMigRDWDataValue.PlainDate(ADate: TDateTime): string;
begin
  Result := IntToStr(Round(Double(ADate) * 86400000));
end;

function TRALMigRDWDataValue.PureName: string;
begin
  Result := FName;
end;

function TRALMigRDWDataValue.ToJSON: string;
const
  CEncoded: array[Boolean] of string = ('false', 'true');
begin
  if FJsonMode = jmPureJSON then
  begin
    if FName = '' then
      Result := FText
    else
      Result := '{"' + PureName + '": ' + FText + '}';
  end
  else
    Result := '{"ObjectType":"toDataset", "Direction":"odINOUT", "Encoded":"' + CEncoded[FEncoded] +
      '", "ValueType":"ovDataSet", "' + FName + '":[' + FText + ']}';
end;

{ TRALMigRDW21DataValue }

function TRALMigRDW21DataValue.PlainDate(ADate: TDateTime): string;
begin
  Result := IntToStr(DateTimeToUnix(ADate));
end;

function TRALMigRDW21DataValue.PureName: string;
begin
  Result := FAsWritten;
end;

end.
