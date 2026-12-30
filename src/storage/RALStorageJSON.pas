/// Base unit for the Storage exporter in JSON format
unit RALStorageJSON;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, DB, DateUtils, FMTBcd,
  RALExceptions, RALErrorCodes, RALTypes, RALStorage, RALTools, RALBase64, RALStream,
  RALMIMETypes, RALStorageTypes, RALJson;

type
  /// The layout of the JSON: RAL's DBWare document or a plain array of records.
  TRALJSONType = (jtDBWare, jtRAW);

  /// How values are written in JSON.
  TRALJSONFormatOptions = class(TPersistent)
  private
    FCustomDateTimeFormat: StringRAL;
    FDateTimeFormat: TRALDateTimeFormat;
    FDateTimeIsUTC: boolean;
  protected
    procedure AssignTo(ADest: TPersistent); override;
  public
    constructor Create;

    /// Reads the options from a stream.
    procedure LoadPropsFromStream(AWriter: TRALBinaryWriter);
    /// Writes the options to a stream.
    procedure SavePropsToStream(AWriter: TRALBinaryWriter);
  published
    /// The date format of dtfCustom.
    property CustomDateTimeFormat: StringRAL read FCustomDateTimeFormat write FCustomDateTimeFormat;
    /// How dates are written.
    property DateTimeFormat: TRALDateTimeFormat read FDateTimeFormat write FDateTimeFormat;
    { dtfISO8601 only: whether the TDateTime values are UTC. True (the default,
      see RALJSONDateTimeIsUTC) writes them with 'Z', as always; False says they
      are local time - a timestamp without time zone, say - and writes the real
      offset ('2026-09-22T06:51:24.000-03:00'), so a browser does not shift them. }
    property DateTimeIsUTC: boolean read FDateTimeIsUTC write FDateTimeIsUTC;
  end;

  /// Base of the JSON storages.
  TRALStorageJSON = class(TRALStorage)
  private
    FFormatOptions: TRALJSONFormatOptions;
  protected
    /// A date by DateTimeFormat.
    function JSONFormatDateTime(AValue: TDateTime): StringRAL;
    { Puts AValue, never null, into the field at AIndex by that field's RAL
      type - what both readers do for each value of a record. Raises for a
      value that is not of that type. }
    procedure ReadFieldValue(AIndex: IntegerRAL; AValue: TRALJSONValue);
    /// AValue as a quoted JSON string, escaped.
    function StringToJSONString(AValue: StringRAL): StringRAL;
    /// A blob as a base64 JSON string.
    function WriteBlob(AValue: TStream): StringRAL;
    /// A JSON boolean.
    function WriteBoolean(AValue: Boolean): StringRAL;
    /// One ASCII byte straight into the stream: the separators and brackets
    procedure WriteCharToStream(AStream: TStream; AValue: Byte);
    /// A date as a JSON value.
    function WriteDateTime(AValue: TDateTime): StringRAL;
    { A decimal of the RAW format: a JSON number with every digit, so whoever
      reads it from outside still finds the number it always found. }
    function WriteFieldBCD(AFieldName: StringRAL; const AValue: TBcd): StringRAL;
    /// A name: blob pair.
    function WriteFieldBlob(AFieldName: StringRAL; AValue: TStream): StringRAL;
    /// A name: boolean pair.
    function WriteFieldBoolean(AFieldName: StringRAL; AValue: Boolean): StringRAL;
    /// A name: date pair.
    function WriteFieldDateTime(AFieldName: StringRAL; AValue: TDateTime): StringRAL;
    /// A name: number pair.
    function WriteFieldFloat(AFieldName: StringRAL; AValue: Double): StringRAL;
    /// A name: integer pair.
    function WriteFieldInt64(AFieldName: StringRAL; AValue: Int64RAL): StringRAL;
    /// A name: null pair.
    function WriteFieldNull(AFieldName: StringRAL): StringRAL;
    /// A name: string pair.
    function WriteFieldString(AFieldName: StringRAL; AValue: StringRAL): StringRAL;
    /// A JSON number.
    function WriteFloat(AValue: Double): StringRAL;
    /// A JSON integer.
    function WriteInt64(AValue: Int64RAL): StringRAL;
    /// A JSON string.
    function WriteString(AValue: StringRAL): StringRAL;
    /// Writes the bytes of AValue.
    procedure WriteStringToStream(AStream: TStream; AValue: StringRAL);
  public
    constructor Create;
    destructor Destroy; override;
  published
    /// How values are written.
    property FormatOptions: TRALJSONFormatOptions read FFormatOptions
      write FFormatOptions;
  end;

  /// A dataset as a plain JSON array of objects, one per record.
  TRALStorageJSON_RAW = class(TRALStorageJSON)
  protected
    /// Builds the fields of ADataset from the first record.
    procedure ReadFields(ADataset: TDataSet; AJSON: TRALJSONArray);
    /// Appends the records of the array to ADataset.
    procedure ReadRecords(ADataset: TDataSet; AJSON: TRALJSONArray);
    /// Prepares the escaped field names the records are written with.
    procedure WriteFields(ADataset: TDataSet; AStream: TStream);
    /// Writes the records of ADataset.
    procedure WriteRecords(ADataset: TDataSet; AStream: TStream);
  public
    /// The records of ADataset as JSON text.
    function DataSetToJSON(ADataset: TDataSet): StringRAL;
    procedure LoadFromStream(ADataset: TDataSet; AStream: TStream); override;
    procedure SaveToStream(ADataset: TDataSet; AStream: TStream); override;
  end;

  /// A dataset as RAL's DBWare document: header, fields and records.
  TRALStorageJSON_DBWare = class(TRALStorageJSON)
  protected
    /// Builds the fields of ADataset from the field list.
    procedure ReadFields(ADataset: TDataSet; AJSON: TRALJSONObject);
    /// Whether the document carries the RAL signature and a version it reads.
    function ReadHeaders(AJSON: TRALJSONObject): Boolean;
    /// Appends the records of the document to ADataset.
    procedure ReadRecords(ADataset: TDataSet; AJSON: TRALJSONObject);
    /// Writes the field list.
    procedure WriteFields(ADataset: TDataSet; AStream: TStream);
    /// Writes the signature and the version.
    procedure WriteHeaders(ADataset: TDataSet; AStream: TStream);
    /// Writes the records of ADataset.
    procedure WriteRecords(ADataset: TDataSet; AStream: TStream);
  public
    procedure LoadFromStream(ADataset: TDataSet; AStream: TStream); override;
    procedure SaveToStream(ADataset: TDataSet; AStream: TStream); override;
  end;

  /// The storage link of the JSON formats.
  TRALStorageJSONLink = class(TRALStorageLink)
  private
    FFormatOptions: TRALJSONFormatOptions;
    FJSONType: TRALJSONType;
  protected
    function GetContentType: StringRAL; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    function Clone: TRALStorageLink; override;
    function GetStorage: TRALStorage; override;
    procedure LoadPropsFromStream(AWriter: TRALBinaryWriter); override;
    procedure SavePropsToStream(AWriter: TRALBinaryWriter); override;
  published
    /// How values are written.
    property FormatOptions: TRALJSONFormatOptions read FFormatOptions write FFormatOptions;
    /// The layout of the JSON.
    property JSONType: TRALJSONType read FJSONType write FJSONType;
  end;

  {$IF Defined(FPC) or Defined(Delphi2005UP)}
  /// JSON shortcuts on any dataset.
  TRALStorageJSONHelper = class helper for TDataSet
  public
    /// The dataset as a plain JSON array.
    function ToJSON: StringRAL;
    /// The first record as a JSON object.
    function ToJSONObject: StringRAL;
  end;
  {$IFEND}

var
  { The DateTimeIsUTC every new TRALJSONFormatOptions starts with - and so the
    one of TDataSet.ToJSON, which has no options of its own to set. True keeps
    the 'Z' of every version before it; False for data stored as local time }
  RALJSONDateTimeIsUTC: boolean = True;

implementation

{ TRALJSONOptions }

procedure TRALJSONFormatOptions.AssignTo(ADest: TPersistent);
begin
  if ADest is TRALJSONFormatOptions then
  begin
    TRALJSONFormatOptions(ADest).DateTimeFormat := FDateTimeFormat;
    TRALJSONFormatOptions(ADest).DateTimeIsUTC := FDateTimeIsUTC;
    TRALJSONFormatOptions(ADest).CustomDateTimeFormat := FCustomDateTimeFormat;
  end;
end;

constructor TRALJSONFormatOptions.Create;
begin
  FDateTimeFormat := dtfISO8601;
  FDateTimeIsUTC := RALJSONDateTimeIsUTC;
  FCustomDateTimeFormat := 'dd/mm/yyyy hh:nn:ss.zzz';
end;

{ TRALStorageJSON }

constructor TRALStorageJSON.Create;
begin
  inherited;
  FFormatOptions := TRALJSONFormatOptions.Create;
end;

destructor TRALStorageJSON.Destroy;
begin
  FreeAndNil(FFormatOptions);
  inherited Destroy;
end;

{ The code point of the UTF-8 sequence at AIndex of AText, moving AIndex past
  it; a byte that starts no valid sequence is U+FFFD and only that byte is
  taken, as a conversion to UTF-16 would replace it }
function NextCodePoint(const AText: StringRAL; var AIndex: IntegerRAL): Cardinal;
var
  vFirst, vNext: Cardinal;
  vCount, vInt: IntegerRAL;
  vMinimum: Cardinal;
begin
  vFirst := Ord(AText[AIndex]);
  Result := $FFFD;
  if (vFirst >= $C2) and (vFirst <= $DF) then
  begin
    vCount := 1;
    vMinimum := $80;
  end
  else if (vFirst >= $E0) and (vFirst <= $EF) then
  begin
    vCount := 2;
    vMinimum := $800;
  end
  else if (vFirst >= $F0) and (vFirst <= $F4) then
  begin
    vCount := 3;
    vMinimum := $10000;
  end
  else
  begin
    Inc(AIndex);
    Exit;
  end;
  if AIndex + vCount > Length(AText) + POSINISTR - 1 then
  begin
    Inc(AIndex);
    Exit;
  end;
  vNext := vFirst and ($3F shr vCount);
  for vInt := 1 to vCount do
  begin
    vFirst := Ord(AText[AIndex + vInt]);
    if (vFirst < $80) or (vFirst > $BF) then
    begin
      Inc(AIndex);
      Exit;
    end;
    vNext := (vNext shl 6) or (vFirst and $3F);
  end;
  if (vNext < vMinimum) or (vNext > $10FFFF) or ((vNext >= $D800) and (vNext <= $DFFF)) then
  begin
    Inc(AIndex);
    Exit;
  end;
  Inc(AIndex, vCount + 1);
  Result := vNext;
end;

function TRALStorageJSON.StringToJSONString(AValue: StringRAL): StringRAL;
const
  cHex: array[0..15] of AnsiChar = '0123456789ABCDEF';
var
  vInt, vLen, vHigh: IntegerRAL;
  vChr: Cardinal;

  procedure Put(AChr: AnsiChar);
  begin
    if vLen >= Length(Result) then
      SetLength(Result, Length(Result) * 2 + 16);
    Result[POSINISTR + vLen] := AChr;
    Inc(vLen);
  end;

  procedure PutEscape(AChr: AnsiChar);
  begin
    Put('\');
    Put(AChr);
  end;

  procedure PutUnit(AUnit: Cardinal);
  begin
    PutEscape('u');
    Put(cHex[(AUnit shr 12) and 15]);
    Put(cHex[(AUnit shr 8) and 15]);
    Put(cHex[(AUnit shr 4) and 15]);
    Put(cHex[AUnit and 15]);
  end;

begin
  { written into one buffer that grows by doubling, straight from the UTF-8
    bytes: ASCII as it is, everything else as \u escapes }
  SetLength(Result, Length(AValue) + 16);
  vLen := 0;
  vInt := POSINISTR;
  vHigh := RALHighStr(AValue);
  while vInt <= vHigh do
  begin
    vChr := Ord(AValue[vInt]);
    if vChr >= $80 then
      vChr := NextCodePoint(AValue, vInt)
    else
      Inc(vInt);
    case vChr of
      8: PutEscape('b');
      9: PutEscape('t');
      10: PutEscape('n');
      12: PutEscape('f');
      13: PutEscape('r');
      34: PutEscape('"');
      47: PutEscape('/');
      92: PutEscape('\');
      32..33, 35..46, 48..91, 93..126: Put(AnsiChar(vChr));
    else
      if vChr > $FFFF then
      begin
        { past the first plane a character is two UTF-16 units in JSON (a
          surrogate pair): a \u has four digits }
        PutUnit($D800 + ((vChr - $10000) shr 10));
        PutUnit($DC00 + ((vChr - $10000) and $3FF));
      end
      else
        PutUnit(vChr);
    end;
  end;
  SetLength(Result, vLen);
end;

function TRALStorageJSON.JSONFormatDateTime(AValue: TDateTime): StringRAL;
begin
  case FFormatOptions.DateTimeFormat of
    dtfUnix:
      Result := RALDateTimeToUnixText(AValue);
    dtfISO8601:
      Result := RALDateTimeToISO8601(AValue, FFormatOptions.DateTimeIsUTC);
    dtfCustom:
      Result := StringRAL(FormatDateTime(string(FFormatOptions.CustomDateTimeFormat), AValue));
  end;
end;

procedure TRALStorageJSON.WriteStringToStream(AStream: TStream; AValue: StringRAL);
begin
  // the bytes where they are: no copy of the value per write
  if AValue <> '' then
    AStream.WriteBuffer(Pointer(AValue)^, Length(AValue));
end;

procedure TRALStorageJSON.WriteCharToStream(AStream: TStream; AValue: Byte);
begin
  AStream.Write(AValue, 1);
end;

procedure TRALStorageJSON.ReadFieldValue(AIndex: IntegerRAL; AValue: TRALJSONValue);
var
  vBcd: TBcd;
begin
  { AsInt64 and AsNumber raise for what is not a number: AsInteger and AsFloat
    answer -1, which would be stored as if it had been sent }
  case FFieldTypes[AIndex] of
    sftShortInt:
      ReadFieldShortint(FFoundFields[AIndex], AValue.AsInt64);
    sftSmallInt:
      ReadFieldSmallint(FFoundFields[AIndex], AValue.AsInt64);
    sftInteger:
      ReadFieldInteger(FFoundFields[AIndex], AValue.AsInt64);
    sftInt64:
      ReadFieldInt64(FFoundFields[AIndex], AValue.AsInt64);
    sftByte:
      ReadFieldByte(FFoundFields[AIndex], AValue.AsInt64);
    sftWord:
      ReadFieldWord(FFoundFields[AIndex], AValue.AsInt64);
    sftCardinal:
      ReadFieldLongWord(FFoundFields[AIndex], AValue.AsInt64);
    sftQWord:
      ReadFieldInt64(FFoundFields[AIndex], AValue.AsInt64);
    sftDouble:
      ReadFieldFloat(FFoundFields[AIndex], AValue.AsNumber);
    sftBoolean:
      ReadFieldBoolean(FFoundFields[AIndex], AValue.AsBoolean);
    sftString:
      ReadFieldString(FFoundFields[AIndex], AValue.AsString);
    sftBlob:
      ReadFieldStream(FFoundFields[AIndex], AValue.AsString);
    sftMemo:
      ReadFieldString(FFoundFields[AIndex], AValue.AsString);
    sftDateTime:
      begin
        // Unix time, with the decimals of the milliseconds when it has them
        if AValue.JSONType = rjtNumber then
          ReadFieldDateTime(FFoundFields[AIndex], RALUnixSecondsToDateTime(AValue.AsNumber))
        else
          ReadFieldDateTime(FFoundFields[AIndex], AValue.AsString);
      end;
    { the digits as text (DBWare) or as a JSON number (RAW). A number keeps its
      digits only where the JSON backend keeps the text it parsed - Delphi's
      does, fpjson hands back a float's, in the locale or with an exponent -
      and that one is read as the float it became }
    sftBCD:
      if RALTryTextToBCD(AValue.AsString, vBcd) then
        ReadFieldBCD(FFoundFields[AIndex], vBcd)
      else
        ReadFieldFloat(FFoundFields[AIndex], AValue.AsNumber);
  end;
end;

{ The pairs are joined in StringRAL, not through Format: on Delphi Format works
  in UTF-16, and turned every value of every record into UTF-16 and back. }

function TRALStorageJSON.WriteFieldInt64(AFieldName: StringRAL; AValue: Int64RAL)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":' + WriteInt64(AValue);
end;

function TRALStorageJSON.WriteFieldFloat(AFieldName: StringRAL; AValue: Double)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":' + WriteFloat(AValue);
end;

function TRALStorageJSON.WriteFieldBCD(AFieldName: StringRAL; const AValue: TBcd)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":' + RALBCDToText(AValue);
end;

function TRALStorageJSON.WriteFieldBoolean(AFieldName: StringRAL; AValue: Boolean)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":' + WriteBoolean(AValue);
end;

function TRALStorageJSON.WriteFieldString(AFieldName: StringRAL; AValue: StringRAL)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":"' + StringToJSONString(AValue) + '"';
end;

function TRALStorageJSON.WriteFieldBlob(AFieldName: StringRAL; AValue: TStream)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":"' + TRALBase64.Encode(AValue) + '"';
end;

function TRALStorageJSON.WriteFieldDateTime(AFieldName: StringRAL; AValue: TDateTime)
  : StringRAL;
begin
  Result := '"' + AFieldName + '":' + WriteDateTime(AValue);
end;

function TRALStorageJSON.WriteFieldNull(AFieldName: StringRAL): StringRAL;
begin
  Result := '"' + AFieldName + '":null';
end;

function TRALStorageJSON.WriteInt64(AValue: Int64RAL): StringRAL;
begin
  Result := StringRAL(IntToStr(AValue));
end;

function TRALStorageJSON.WriteFloat(AValue: Double): StringRAL;
begin
  Result := StringRAL(FloatToStr(AValue, RALInvariantFormat));
end;

function TRALStorageJSON.WriteBoolean(AValue: Boolean): StringRAL;
begin
  if AValue then
    Result := 'true'
  else
    Result := 'false';
end;

function TRALStorageJSON.WriteString(AValue: StringRAL): StringRAL;
begin
  Result := '"' + StringToJSONString(AValue) + '"';
end;

function TRALStorageJSON.WriteBlob(AValue: TStream): StringRAL;
begin
  Result := '"' + TRALBase64.Encode(AValue) + '"';
end;

function TRALStorageJSON.WriteDateTime(AValue: TDateTime): StringRAL;
begin
  if FFormatOptions.DateTimeFormat = dtfUnix then
    Result := JSONFormatDateTime(AValue)
  else
    Result := '"' + JSONFormatDateTime(AValue) + '"';
end;

{ TRALStorageJSON_RAW }

procedure TRALStorageJSON_RAW.WriteFields(ADataset: TDataSet; AStream: TStream);
var
  vInt: IntegerRAL;
begin
  SetLength(FFieldNames, ADataset.FieldCount);
  SetLength(FFieldTypes, ADataset.FieldCount);

  for vInt := 0 to Pred(ADataset.FieldCount) do
  begin
    { escaped once here, for every record: an alias may hold a quote or a
      backslash, and opensql runs the SQL the client sends }
    FFieldNames[vInt] := StringToJSONString(CharCaseValue(StringRAL(ADataset.Fields[vInt].FieldName)));
    FFieldTypes[vInt] := TRALDB.FieldTypeToRALFieldType(ADataset.Fields[vInt].DataType);
  end;
end;

{ Every piece goes straight into the stream, with no row assembled in a
  string first. }
procedure TRALStorageJSON_RAW.WriteRecords(ADataset: TDataSet; AStream: TStream);
var
  vBookMark: TBookMark;
  vValue: StringRAL;
  vVirg1, vVirg2: Boolean;
  vInt: IntegerRAL;
  vMem: TStream;
begin
  vBookMark := BeginRecords(ADataset);
  try
    vVirg1 := False;
    while not ADataset.EOF do
    begin
      if vVirg1 then
        WriteCharToStream(AStream, Ord(','));
      WriteCharToStream(AStream, Ord('{'));

      vVirg2 := False;
      for vInt := 0 to Pred(ADataset.FieldCount) do
      begin
        if not ADataset.Fields[vInt].IsNull then
        begin
          case FFieldTypes[vInt] of
            sftShortInt, sftSmallInt, sftInteger,
            sftInt64, sftByte, sftWord, sftCardinal,
            sftQWord:
              vValue := WriteFieldInt64(FFieldNames[vInt], ADataset.Fields[vInt].AsLargeInt);
            sftDouble:
              vValue := WriteFieldFloat(FFieldNames[vInt], ADataset.Fields[vInt].AsFloat);
            sftBCD:
              vValue := WriteFieldBCD(FFieldNames[vInt], ADataset.Fields[vInt].AsBCD);
            sftBoolean:
              vValue := WriteFieldBoolean(FFieldNames[vInt], ADataset.Fields[vInt].AsBoolean);
            { a memo is text, as the readers take it (see RALStorageBIN) }
            sftString, sftMemo:
              vValue := WriteFieldString(FFieldNames[vInt], StringRAL(ADataset.Fields[vInt].AsWideString));
            sftBlob:
              begin
                vMem := TMemoryStream.Create;
                try
                  TBlobField(ADataset.Fields[vInt]).SaveToStream(vMem);
                  vValue := WriteFieldBlob(FFieldNames[vInt], vMem);
                finally
                  vMem.Free
                end;
              end;
            sftDateTime:
              vValue := WriteFieldDateTime(FFieldNames[vInt],
                ADataset.Fields[vInt].AsDateTime);
          end;
        end
        else
        begin
          vValue := WriteFieldNull(FFieldNames[vInt]);
        end;

        if vVirg2 then
          WriteCharToStream(AStream, Ord(','));

        WriteStringToStream(AStream, vValue);
        vVirg2 := True;
      end;

      WriteCharToStream(AStream, Ord('}'));

      vVirg1 := True;
      ADataset.Next;
    end;
  finally
    EndRecords(ADataset, vBookMark);
  end;
end;

procedure TRALStorageJSON_RAW.ReadFields(ADataset: TDataSet; AJSON: TRALJSONArray);
const
  MAX_JSONSTRING = 255;
var
  vjObj: TRALJSONObject;
  vInt, vSize: IntegerRAL;
  vInt64: Int64;
  vName: StringRAL;
  vField: TField;
  vType: TFieldType;
  vjValue: TRALJSONValue;
begin
  if ADataset.Active then
    ADataset.Close;

  if AJSON.Count = 0 then
    Exit;

  ADataset.FieldDefs.Clear;

  { the first record names the fields - see LoadFromStream. Get once: every
    call wraps the value anew, and the wrapper lives as long as AJSON }
  vjValue := AJSON.Get(0);
  if not (vjValue is TRALJSONObject) then
    raise ERALException.Create(ecInvalidJSONFormat);
  vjObj := TRALJSONObject(vjValue);

  SetLength(FFieldNames, vjObj.Count);
  SetLength(FFieldTypes, vjObj.Count);
  SetLength(FFoundFields, vjObj.Count);

  for vInt := 0 to Pred(vjObj.Count) do
  begin
    vName := vjObj.GetName(vInt);
    vField := ADataset.Fields.FindField(string(vName));
    if vField <> nil then
    begin
      vType := vField.DataType;
      vSize := vField.Size;
    end
    else
    begin
      vjValue := vjObj.Get(vInt);
      { a value of no listed type - an object, an array - is text. Text gets
        the wide types the other readers build (RALFieldTypeToFieldType): an
        ftString is ANSI on Delphi, and loses what CP_ACP has no place for }
      vType := ftWideString;
      vSize := MAX_JSONSTRING;
      case vjValue.JSONType of
        rjtString:
          if Length(vjValue.AsString) > MAX_JSONSTRING then
          begin
            vType := ftWideMemo;
            vSize := 0;
          end;
        rjtNumber:
          begin
            vSize := 0;
            { the text decides, not the double: past 2^53 every double is a
              whole number, and a decimal of twenty digits would read as an
              integer }
            if TryStrToInt64(string(vjValue.AsString), vInt64) then
              vType := ftLargeint
            else
              vType := ftFloat;
          end;
        rjtBoolean:
          begin
            vSize := 0;
            vType := ftBoolean;
          end;
      end;
    end;
    FFieldNames[vInt] := vName;
    FFoundFields[vInt] := nil;
    FFieldTypes[vInt] := TRALDB.FieldTypeToRALFieldType(vType);

    ADataset.FieldDefs.Add(string(vName), vType, vSize);
  end;

  RALStorageOpen(ADataset);

  for vInt := 0 to Pred(ADataset.FieldCount) do
  begin
    vName := StringRAL(ADataset.Fields[vInt].FieldName);

    for vSize := 0 to Pred(vjObj.Count) do
    begin
      if RALSameName(vName, FFieldNames[vSize]) then
      begin
        FFoundFields[vSize] := ADataset.Fields[vInt];
        Break;
      end;
    end;
  end;
end;

procedure TRALStorageJSON_RAW.ReadRecords(ADataset: TDataSet; AJSON: TRALJSONArray);
var
  vjValue: TRALJSONValue;
  vjObj: TRALJSONObject;
  vInt64: Int64RAL;
  vInt: IntegerRAL;
begin
  ADataset.DisableControls;
  LiftReadOnly;
  try
    vInt64 := 0;
    while vInt64 < AJSON.Count do
    begin
      vjValue := AJSON.Get(vInt64);
      if not (vjValue is TRALJSONObject) then
        raise ERALException.Create(ecInvalidJSONFormat);
      vjObj := TRALJSONObject(vjValue);

      { values go by name (RFC 8259: the members of an object have no order),
        and a member that is null or missing leaves the field null }
      ADataset.Append;
      for vInt := 0 to Pred(Length(FFieldTypes)) do
      begin
        vjValue := vjObj.Find(FFieldNames[vInt]);
        if (vjValue <> nil) and not vjValue.IsNull then
          ReadFieldValue(vInt, vjValue);
      end;
      ADataset.Post;
      RALStoragePosted(ADataset);
      vInt64 := vInt64 + 1;
    end;
  finally
    { in a finally: a record that fails must not leave the read-only fields
      writable and the controls disabled }
    RestoreReadOnly;
    ADataset.EnableControls;
  end;

  SetLength(FFieldNames, 0);
  SetLength(FFieldTypes, 0);
  SetLength(FFoundFields, 0);
end;

procedure TRALStorageJSON_RAW.SaveToStream(ADataset: TDataSet; AStream: TStream);
begin
  WriteStringToStream(AStream, '[');
  WriteFields(ADataset, AStream);
  WriteRecords(ADataset, AStream);
  WriteStringToStream(AStream, ']');
end;

function TRALStorageJSON_RAW.DataSetToJSON(ADataset: TDataSet): StringRAL;
var
  AStrStream: TRALStringStream;
begin
  Result := '';
  AStrStream := TRALStringStream.Create;
  try
    SaveToStream(ADataSet, AStrStream);
    Result := AStrStream.DataString;
  finally
    FreeAndNil(AStrStream);
  end;
end;

{ Every reader below checks the type of what it is about to walk: the stream
  is whatever came over the wire (a server's answer to a memtable, a client's
  delta to applyupdates), and valid JSON of the wrong shape is refused. }
procedure TRALStorageJSON_RAW.LoadFromStream(ADataset: TDataSet; AStream: TStream);
var
  vjValue: TRALJSONValue;
begin
  vjValue := TRALJSON.ParseJSON(AStream);
  try
    if vjValue <> nil then
    begin
      if not (vjValue is TRALJSONArray) then
        raise ERALException.Create(ecInvalidJSONFormat);
      ReadFields(ADataset, TRALJSONArray(vjValue));
      ReadRecords(ADataset, TRALJSONArray(vjValue));
    end;
  finally
    FreeAndNil(vjValue);
  end;
end;

{ TRALStorageJSON_DBWare }

procedure TRALStorageJSON_DBWare.WriteHeaders(ADataset: TDataSet; AStream: TStream);
var
  vJson: StringRAL;
begin
  vJson := StringRAL(Format('"sign":"RAL","version":%d', [GetStoreVersion]));
  WriteStringToStream(AStream, vJson);
end;

procedure TRALStorageJSON_DBWare.WriteFields(ADataset: TDataSet; AStream: TStream);
var
  vInt: IntegerRAL;
  vByte: Byte;
  vType: TRALFieldType;
begin
  WriteStringToStream(AStream, ',"fd":[');

  SetLength(FFieldNames, ADataset.FieldCount);
  SetLength(FFieldTypes, ADataset.FieldCount);

  for vInt := 0 to Pred(ADataset.FieldCount) do
  begin
    if vInt > 0 then
      WriteCharToStream(AStream, Ord(','));
    WriteCharToStream(AStream, Ord('['));

    // name
    FFieldNames[vInt] := CharCaseValue(StringRAL(ADataset.Fields[vInt].FieldName));
    WriteStringToStream(AStream, WriteString(FFieldNames[vInt]) + ',');

    // type
    vType := TRALDB.FieldTypeToRALFieldType(ADataset.Fields[vInt].DataType);
    WriteStringToStream(AStream, WriteInt64(Ord(vType)) + ',');
    FFieldTypes[vInt] := vType;

    // flags
    vByte := TRALDB.GetFieldProviderFlags(ADataset.Fields[vInt]);
    WriteStringToStream(AStream, WriteInt64(vByte) + ',');

    // size
    WriteStringToStream(AStream, WriteInt64(ADataset.Fields[vInt].Size));

    // a decimal also says its precision - Size is its scale (see RALStorageBIN)
    if vType = sftBCD then
      WriteStringToStream(AStream, ',' + WriteInt64(RALFieldPrecision(ADataset.Fields[vInt])));

    WriteCharToStream(AStream, Ord(']'));
  end;

  WriteCharToStream(AStream, Ord(']'));
end;

// same as TRALStorageJSON_RAW.WriteRecords: straight into the stream, no row string
procedure TRALStorageJSON_DBWare.WriteRecords(ADataset: TDataSet; AStream: TStream);
var
  vBookMark: TBookMark;
  vValue: StringRAL;
  vVirg1, vVirg2: Boolean;
  vInt: IntegerRAL;
  vMem: TStream;
begin
  WriteStringToStream(AStream, ',"rc":[');

  vBookMark := BeginRecords(ADataset);
  try
    vVirg1 := False;
    while not ADataset.EOF do
    begin
      if vVirg1 then
        WriteCharToStream(AStream, Ord(','));
      WriteCharToStream(AStream, Ord('['));

      vVirg2 := False;
      for vInt := 0 to Pred(ADataset.FieldCount) do
      begin
        { a null is null: written as the field's value, it came back as 0, an
          empty text or False - the reader always skipped a JSON null, and
          nothing ever wrote one }
        if ADataset.Fields[vInt].IsNull then
          vValue := 'null'
        else
        case FFieldTypes[vInt] of
          sftShortInt, sftSmallInt, sftInteger, sftInt64, sftByte, sftWord, sftCardinal,
            sftQWord:
            vValue := WriteInt64(ADataset.Fields[vInt].AsLargeInt);
          sftDouble:
            vValue := WriteFloat(ADataset.Fields[vInt].AsFloat);
          // RAL's own format: the digits as text, exact whatever the JSON backend
          sftBCD:
            vValue := WriteString(RALBCDToText(ADataset.Fields[vInt].AsBCD));
          sftBoolean:
            vValue := WriteBoolean(ADataset.Fields[vInt].AsBoolean);
          // the memo as text, as in the RAW writer
          sftString, sftMemo:
            vValue := WriteString(StringRAL(ADataset.Fields[vInt].AsString));
          sftBlob:
            begin
              vMem := TMemoryStream.Create;
              try
                TBlobField(ADataset.Fields[vInt]).SaveToStream(vMem);
                vValue := WriteBlob(vMem);
              finally
                vMem.Free
              end;
            end;
          sftDateTime:
            vValue := WriteDateTime(ADataset.Fields[vInt].AsDateTime);
        end;

        if vVirg2 then
          WriteCharToStream(AStream, Ord(','));

        WriteStringToStream(AStream, vValue);
        vVirg2 := True;
      end;

      WriteCharToStream(AStream, Ord(']'));

      vVirg1 := True;
      ADataset.Next;
    end;
  finally
    EndRecords(ADataset, vBookMark);
  end;

  WriteCharToStream(AStream, Ord(']'));
end;

function TRALStorageJSON_DBWare.ReadHeaders(AJSON: TRALJSONObject): Boolean;
var
  vSign, vVersion: TRALJSONValue;
begin
  Result := False;
  if AJSON = nil then
    Exit;

  // Get answers nil for a member that is not there
  vSign := AJSON.Get('sign');
  vVersion := AJSON.Get('version');

  if (vSign = nil) or (vVersion = nil) or (vSign.AsString <> 'RAL') or
     (vVersion.AsInteger <> GetStoreVersion) then
    raise ERALException.Create(ecInvalidJSONFormat);

  Result := True;
end;

procedure TRALStorageJSON_DBWare.ReadFields(ADataset: TDataSet; AJSON: TRALJSONObject);
var
  vInt, vSize: IntegerRAL;
  vName: StringRAL;
  vType: TFieldType;
  vTypeOrd, vSizeValue: Int64RAL;
  vFlags: TBytes;
  vjValue: TRALJSONValue;
  vjArr1, vjArr2: TRALJSONArray;
  vField: TFieldDef;
begin
  if ADataset.Active then
    ADataset.Close;

  ADataset.FieldDefs.Clear;

  // see TRALStorageJSON_RAW.LoadFromStream and ReadFields
  vjValue := AJSON.Get('fd');
  if vjValue is TRALJSONArray then
  begin
    vjArr1 := TRALJSONArray(vjValue);
    SetLength(FFieldNames, vjArr1.Count);
    SetLength(FFieldTypes, vjArr1.Count);
    SetLength(FFoundFields, vjArr1.Count);
    SetLength(vFlags, vjArr1.Count);

    for vInt := 0 to Pred(vjArr1.Count) do
    begin
      // a field is [name, type, flags, size]
      vjValue := vjArr1.Get(vInt);
      if not (vjValue is TRALJSONArray) or (TRALJSONArray(vjValue).Count < 4) then
        raise ERALException.Create(ecInvalidJSONFormat);
      vjArr2 := TRALJSONArray(vjValue);

      // name
      vName := vjArr2.Get(0).AsString;
      FFieldNames[vInt] := vName;

      // type - checked whole, before it becomes an enum (see RALStorageBIN)
      vTypeOrd := vjArr2.Get(1).AsInteger;
      if not RALIsFieldTypeOrdinal(vTypeOrd) then
        raise ERALException.Create(ecInvalidJSONFormat);
      vType := TRALDB.RALFieldTypeToFieldType(TRALFieldType(vTypeOrd));
      FFieldTypes[vInt] := TRALFieldType(vTypeOrd);

      // flags
      vFlags[vInt] := vjArr2.Get(2).AsInteger;

      // size - checked whole, as the type (see RALStorageBIN)
      vSizeValue := vjArr2.Get(3).AsInt64;
      if not RALIsFieldSize(FFieldTypes[vInt], vSizeValue) then
        raise ERALException.Create(ecInvalidJSONFormat);
      vSize := vSizeValue;

      vField := ADataset.FieldDefs.AddFieldDef;
      vField.Name := string(vName);
      vField.DataType := vType;

      if FFieldTypes[vInt] in [sftString, sftBCD] then
        vField.Size := vSize
      else
        vField.Size := 0;

      // a decimal also says its precision - Size is its scale
      if FFieldTypes[vInt] = sftBCD then
        vField.Precision := RALDecimalPrecision(vjArr2.Get(4).AsInteger);

      if (FFieldTypes[vInt] = sftDouble) and (vSize > 0) then
        vField.Precision := vSize;

      if vFlags[vInt] and 1 > 0 then
        vField.Attributes := vField.Attributes + [faReadonly];

      vField.Required := vFlags[vInt] and 2 > 0;
      if vFlags[vInt] and 2 > 0 then
        vField.Attributes := vField.Attributes + [faRequired];

      FFoundFields[vInt] := nil;
    end;

    RALStorageOpen(ADataset);

    for vInt := 0 to Pred(ADataset.FieldCount) do
    begin
      vName := StringRAL(ADataset.Fields[vInt].FieldName);

      for vSize := 0 to Pred(vjArr1.Count) do
      begin
        if RALSameName(vName, FFieldNames[vSize]) then
        begin
          FFoundFields[vSize] := ADataset.Fields[vInt];
          Break;
        end;
      end;
    end;
  end;
end;

procedure TRALStorageJSON_DBWare.ReadRecords(ADataset: TDataSet; AJSON: TRALJSONObject);
var
  vInt64: Int64RAL;
  vInt, vCount: IntegerRAL;
  vjArr1, vjArr2: TRALJSONArray;
  vjValue: TRALJSONValue;
begin
  // see TRALStorageJSON_RAW.LoadFromStream, ReadFields and ReadRecords
  vjValue := AJSON.Get('rc');
  if vjValue is TRALJSONArray then
  begin
    vjArr1 := TRALJSONArray(vjValue);
    ADataset.DisableControls;
    LiftReadOnly;
    try
      vInt64 := 0;
      while vInt64 < vjArr1.Count do
      begin
        vjValue := vjArr1.Get(vInt64);
        if not (vjValue is TRALJSONArray) then
          raise ERALException.Create(ecInvalidJSONFormat);
        vjArr2 := TRALJSONArray(vjValue);

        vCount := vjArr2.Count;
        if vCount > Length(FFieldTypes) then
          vCount := Length(FFieldTypes);

        ADataset.Append;
        for vInt := 0 to Pred(vCount) do
        begin
          vjValue := vjArr2.Get(vInt);
          if not vjValue.IsNull then
            ReadFieldValue(vInt, vjValue);
        end;
        ADataset.Post;
        RALStoragePosted(ADataset);
        vInt64 := vInt64 + 1;
      end;
    finally
      RestoreReadOnly;
      ADataset.EnableControls;
    end;
  end;

  SetLength(FFieldNames, 0);
  SetLength(FFieldTypes, 0);
  SetLength(FFoundFields, 0);
end;

procedure TRALStorageJSON_DBWare.SaveToStream(ADataset: TDataSet; AStream: TStream);
begin
  WriteStringToStream(AStream, '{');
  WriteHeaders(ADataset, AStream);
  WriteFields(ADataset, AStream);
  WriteRecords(ADataset, AStream);
  WriteStringToStream(AStream, '}');
end;

procedure TRALStorageJSON_DBWare.LoadFromStream(ADataset: TDataSet; AStream: TStream);
var
  vjValue: TRALJSONValue;
begin
  vjValue := TRALJSON.ParseJSON(AStream);
  try
    // see TRALStorageJSON_RAW.LoadFromStream
    if (vjValue <> nil) and not (vjValue is TRALJSONObject) then
      raise ERALException.Create(ecInvalidJSONFormat);
    if ReadHeaders(TRALJSONObject(vjValue)) then
    begin
      ReadFields(ADataset, TRALJSONObject(vjValue));
      ReadRecords(ADataset, TRALJSONObject(vjValue));
    end;
  finally
    FreeAndNil(vjValue);
  end;
end;

{ TRALStorageJSONLink }

function TRALStorageJSONLink.GetContentType: StringRAL;
begin
  Result := rctAPPLICATIONJSON;
end;

function TRALStorageJSONLink.Clone: TRALStorageLink;
begin
  Result := inherited Clone;
  if Result = nil then
    Exit;

  TRALStorageJSONLink(Result).JSONType := FJSONType;
  TRALStorageJSONLink(Result).FormatOptions.Assign(FFormatOptions);
end;

constructor TRALStorageJSONLink.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FJSONType := jtDBWare;
  FFormatOptions := TRALJSONFormatOptions.Create;
  SetStorageFormat(rsfJSON);
end;

destructor TRALStorageJSONLink.Destroy;
begin
  FreeAndNil(FFormatOptions);
  inherited Destroy;
end;

function TRALStorageJSONLink.GetStorage: TRALStorage;
begin
  { an if, not a case: on the DBWare server FJSONType is a byte of the request
    body (LoadPropsFromStream), and any value must leave Result set }
  if FJSONType = jtRAW then
    Result := TRALStorageJSON_RAW.Create
  else
    Result := TRALStorageJSON_DBWare.Create;

  Result.FieldCharCase := FieldCharCase;

  with TRALStorageJSON(Result) do
  begin
    FormatOptions.CustomDateTimeFormat := FFormatOptions.CustomDateTimeFormat;
    FormatOptions.DateTimeFormat := FFormatOptions.DateTimeFormat;
  end;
end;

procedure TRALStorageJSONLink.LoadPropsFromStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  FJSONType := TRALJSONType(AWriter.ReadEnum(Ord(High(TRALJSONType))));
  FFormatOptions.LoadPropsFromStream(AWriter);
end;

procedure TRALStorageJSONLink.SavePropsToStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  AWriter.WriteByte(Ord(FJSONType));
  FFormatOptions.SavePropsToStream(AWriter);
end;

procedure TRALJSONFormatOptions.LoadPropsFromStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  // see TRALCSVFormatOptions.LoadPropsFromStream
  FDateTimeFormat := TRALDateTimeFormat(AWriter.ReadEnum(Ord(High(TRALDateTimeFormat))));
  if FDateTimeFormat = dtfCustom then
    FCustomDateTimeFormat := AWriter.ReadString;
end;

procedure TRALJSONFormatOptions.SavePropsToStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  AWriter.WriteByte(Ord(FDateTimeFormat));
  if FDateTimeFormat = dtfCustom then
    AWriter.WriteString(FCustomDateTimeFormat);
end;

{ TRALStorageJSONHelper }

{$IF Defined(FPC) or Defined(Delphi2005UP)}
function TRALStorageJSONHelper.ToJSON: StringRAL;
var
  AStrStream: TRALStringStream;
  StorageJSON: TRALStorageJSON_RAW;
begin
  Result := '';
  AStrStream := TRALStringStream.Create;
  StorageJSON := TRALStorageJSON_RAW.Create;
  try
    StorageJSON.SaveToStream(Self, AStrStream);
    Result := AStrStream.DataString;
  finally
    FreeAndNil(StorageJSON);
    FreeAndNil(AStrStream);
  end;
end;

function TRALStorageJSONHelper.ToJSONObject: StringRAL;
var
  JSON: TRALJSONValue;
begin
  Result := '';
  try
    try
      JSON := TRALJSON.ParseJSON(ToJSON);
      Result := TRALJSONObject(TRALJSONArray(JSON).Get(0)).ToJson;
    finally
      FreeAndNil(JSON);
    end;
  except
    Result := '';
  end;
end;

{$IFEND}

initialization
  RegisterClass(TRALStorageJSONLink);
  RegisterStorageLink(rsfJSON, TRALStorageJSONLink);

finalization
  UnregisterStorageLink(TRALStorageJSONLink);

end.
