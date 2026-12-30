/// Base unit for the Storage exporter in csv format
unit RALStorageCSV;

interface

{$I ..\core\PascalRAL.inc}

uses
  Classes, SysUtils, DB, DateUtils, FMTBcd,
  RALTypes, RALStorage, RALTools, RALMIMETypes, RALStorageTypes, RALBase64, RALStream;

type

  /// How values are written in a CSV.
  TRALCSVFormatOptions = class(TPersistent)
  private
    FBoolFalseStr: StringRAL;
    FBoolTrueStr: StringRAL;
    FColumnSeparator: CharRAL;
    FCustomDateFormat: StringRAL;
    FCustomTimeFormat: StringRAL;
    FDateTimeFormat: TRALDateTimeFormat;
    FDecimalSeparator: CharRAL;
    FThousandSeparator: CharRAL;
  protected
    procedure AssignTo(ADest: TPersistent); override;
  public
    constructor Create;

    /// Reads the options from a stream.
    procedure LoadPropsFromStream(AWriter: TRALBinaryWriter);
    /// Writes the options to a stream.
    procedure SavePropsToStream(AWriter: TRALBinaryWriter);
  published
    /// The text of False.
    property BoolFalseStr: StringRAL read FBoolFalseStr write FBoolFalseStr;
    /// The text of True.
    property BoolTrueStr: StringRAL read FBoolTrueStr write FBoolTrueStr;
    /// The column separator.
    property ColumnSeparator: CharRAL read FColumnSeparator write FColumnSeparator;
    /// The date format of dtfCustom.
    property CustomDateFormat: StringRAL read FCustomDateFormat write FCustomDateFormat;
    /// The time format of dtfCustom.
    property CustomTimeFormat: StringRAL read FCustomTimeFormat write FCustomTimeFormat;
    /// How dates are written.
    property DateTimeFormat: TRALDateTimeFormat read FDateTimeFormat write FDateTimeFormat;
    /// The decimal separator of numbers.
    property DecimalSeparator: CharRAL read FDecimalSeparator write FDecimalSeparator;
    /// The thousand separator of numbers.
    property ThousandSeparator: CharRAL read FThousandSeparator write FThousandSeparator;
  end;

  /// The values of one CSV line, as TRALStorageCSV.ReadLine gives them.
  TRALCSVValues = array of StringRAL;

  /// Writes and reads a dataset as CSV, a header line first.
  TRALStorageCSV = class(TRALStorage)
  private
    FFormatOptions: TRALCSVFormatOptions;
    /// Bytes read ahead from the stream being loaded.
    FReadBuffer: TBytes;
    /// Bytes held in FReadBuffer.
    FReadCount: IntegerRAL;
    /// The next byte of FReadBuffer to take.
    FReadIndex: IntegerRAL;
    /// Where in the stream FReadBuffer starts.
    FReadStart: Int64RAL;
    /// The stream FReadBuffer was read from, nil outside a load.
    FReadStream: TStream;
    FUseUTF8BOM: boolean;

    /// The next byte of AStream, through the read-ahead buffer; False at its end.
    function NextByte(AStream: TStream; out AByte: Byte): boolean;
  protected
    /// A boolean as BoolTrueStr or BoolFalseStr.
    function CSVFormatBoolean(AValue: Boolean): StringRAL;
    /// A date by DateTimeFormat.
    function CSVFormatDateTime(AValue: TDateTime): StringRAL;
    /// A number with the separators of the options.
    function CSVFormatFloat(AValue: Double): StringRAL;
    /// a memo quoted whole, line breaks included
    function CSVFormatMemo(AValue: StringRAL): StringRAL;
    /// format settings built from FormatOptions on top of the machine defaults
    function CSVFormatSettings: TFormatSettings;
    /// A blob as quoted base64.
    function CSVFormatStream(AValue: TStream): StringRAL;
    /// A text quoted whole, its quotes doubled (RFC 4180).
    function CSVFormatString(AValue: StringRAL): StringRAL;
    /// Whether AValue starts and ends with a quote.
    function CSVIsQuoted(const AValue: StringRAL): boolean;
    /// Reads a date by DateTimeFormat; False when it is not one.
    function CSVParseDateTime(const AValue: StringRAL; var ADate: TDateTime): boolean;
    /// strips the outer quotes of a value that came quoted
    function CSVUnquote(const AValue: StringRAL): StringRAL;
    /// Builds the fields of ADataset from the header line.
    procedure ReadFields(ADataset: TDataSet; AStream: TStream);
    { The values of the next line, the stream left after it. Read through a
      buffer of its own, so AStream must be seekable. }
    function ReadLine(AStream: TStream): TRALCSVValues;
    /// Appends the records of the stream to ADataset.
    procedure ReadRecords(ADataset: TDataSet; AStream: TStream);
    /// Writes the header line.
    procedure WriteFields(ADataset: TDataSet; AStream: TStream);
    /// Writes the records of ADataset.
    procedure WriteRecords(ADataset: TDataSet; AStream: TStream);
    /// Writes the bytes of AValue.
    procedure WriteStringToStream(AStream: TStream; AValue: StringRAL);
  public
    constructor Create;
    destructor Destroy; override;

    procedure LoadFromStream(ADataset: TDataSet; AStream: TStream); override;
    procedure SaveToStream(ADataset: TDataSet; AStream: TStream); override;
  published
    /// How values are written.
    property FormatOptions: TRALCSVFormatOptions read FFormatOptions write FFormatOptions;
    /// Whether the file starts with the UTF-8 BOM.
    property UseUTF8BOM: boolean read FUseUTF8BOM write FUseUTF8BOM;
  end;

  /// The storage link of the CSV format.
  TRALStorageCSVLink = class(TRALStorageLink)
  private
    FFormatOptions: TRALCSVFormatOptions;
    FUseUTF8BOM: boolean;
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
    property FormatOptions: TRALCSVFormatOptions read FFormatOptions write FFormatOptions;
    /// Whether the file starts with the UTF-8 BOM.
    property UseUTF8BOM: boolean read FUseUTF8BOM write FUseUTF8BOM;
  end;

implementation

uses
  RALFloatText;

{ AText as a double with ADecimal as its decimal separator, the nearest one
  (RALParseDouble); TryStrToFloat with AFormat keeps the text it does not take. }
function CSVTryFloat(const AText: StringRAL; ADecimal: CharRAL;
  const AFormat: TFormatSettings; out AValue: Double): boolean;
var
  vText: StringRAL;
  vPos: IntegerRAL;
begin
  if ADecimal = '.' then
    Result := RALParseDouble(AText, AValue) = rdpNumber
  else
  begin
    { another separator: a '.' is no decimal point there }
    Result := RALPosText('.', AText) = 0;
    if Result then
    begin
      vText := AText;
      vPos := RALPosText(StringRAL(ADecimal), vText);
      if vPos > 0 then
        vText[POSINISTR - 1 + vPos] := '.';
      Result := RALParseDouble(vText, AValue) = rdpNumber;
    end;
  end;
  if not Result then
    Result := TryStrToFloat(string(AText), AValue, AFormat);
end;

{ TRALStorageCSVLink }

function TRALStorageCSVLink.Clone: TRALStorageLink;
begin
  Result := inherited Clone;
  if Result = nil then
    Exit;

  TRALStorageCSVLink(Result).UseUTF8BOM := FUseUTF8BOM;
  TRALStorageCSVLink(Result).FormatOptions.Assign(FFormatOptions);
end;

constructor TRALStorageCSVLink.Create(AOwner: TComponent);
begin
  inherited;
  FFormatOptions := TRALCSVFormatOptions.Create;
  FUseUTF8BOM := True;
  SetStorageFormat(rsfCSV);
end;

destructor TRALStorageCSVLink.Destroy;
begin
  FreeAndNil(FFormatOptions);
  inherited;
end;

function TRALStorageCSVLink.GetContentType: StringRAL;
begin
  Result := rctTEXTCSV;
end;

function TRALStorageCSVLink.GetStorage: TRALStorage;
begin
  Result := TRALStorageCSV.Create;
  Result.FieldCharCase := FieldCharCase;

  TRALStorageCSV(Result).UseUTF8BOM := FUseUTF8BOM;
  TRALStorageCSV(Result).FormatOptions.Assign(Self.FormatOptions);
end;

procedure TRALStorageCSVLink.LoadPropsFromStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  FFormatOptions.LoadPropsFromStream(AWriter);
  FUseUTF8BOM := AWriter.ReadBoolean;
end;

procedure TRALStorageCSVLink.SavePropsToStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  FFormatOptions.SavePropsToStream(AWriter);
  AWriter.WriteBoolean(FUseUTF8BOM);
end;

{ TRALStorageCSV }

constructor TRALStorageCSV.Create;
begin
  inherited;
  FFormatOptions := TRALCSVFormatOptions.Create;
end;

destructor TRALStorageCSV.Destroy;
begin
  FreeAndNil(FFormatOptions);
  inherited;
end;

function TRALStorageCSV.CSVFormatBoolean(AValue: Boolean): StringRAL;
begin
  if AValue then
    Result := FFormatOptions.FBoolTrueStr
  else
    Result := FFormatOptions.FBoolFalseStr;
end;

function TRALStorageCSV.CSVFormatDateTime(AValue: TDateTime): StringRAL;
var
  vFormat: StringRAL;
begin
  case FFormatOptions.DateTimeFormat of
    dtfUnix:
      Result := RALDateTimeToUnixText(AValue);
    dtfISO8601:
      Result := RALDateTimeToISO8601(AValue, True);
    dtfCustom:
      begin
        if (Frac(AValue) <> 0) and (Trunc(AValue) <> 0) then
          vFormat := StringRAL(Format('%s %s', [FFormatOptions.CustomDateFormat,
            FFormatOptions.CustomTimeFormat]))
        else if (Frac(AValue) <> 0) and (Trunc(AValue) = 0) then
          vFormat := FFormatOptions.CustomTimeFormat
        else
          vFormat := FFormatOptions.CustomDateFormat;

        Result := StringRAL(FormatDateTime(string(vFormat), AValue));
      end;
  end;

  if FFormatOptions.DateTimeFormat <> dtfUnix then
    Result := '"' + RALTrim(Result) + '"';
end;

function TRALStorageCSV.CSVFormatFloat(AValue: Double): StringRAL;
begin
  Result := StringRAL(FloatToStr(AValue, CSVFormatSettings));
end;

function TRALStorageCSV.CSVFormatSettings: TFormatSettings;
begin
  // a bare local TFormatSettings has every other member undefined; start
  // from the machine defaults and override only what the options say
  Result := {$IFDEF FPC}DefaultFormatSettings{$ELSE}FormatSettings{$ENDIF};
  Result.DecimalSeparator := Char(FFormatOptions.DecimalSeparator);
  Result.ThousandSeparator := Char(FFormatOptions.ThousandSeparator);
  if FFormatOptions.DateTimeFormat = dtfCustom then
  begin
    Result.ShortDateFormat := string(FFormatOptions.CustomDateFormat);
    Result.LongTimeFormat := string(FFormatOptions.CustomTimeFormat);
    Result.ShortTimeFormat := string(FFormatOptions.CustomTimeFormat);
  end;
end;

function TRALStorageCSV.CSVIsQuoted(const AValue: StringRAL): boolean;
begin
  Result := (Length(AValue) >= 2) and (AValue[POSINISTR] = '"') and
    (AValue[RALHighStr(AValue)] = '"');
end;

function TRALStorageCSV.CSVUnquote(const AValue: StringRAL): StringRAL;
begin
  if CSVIsQuoted(AValue) then
    Result := Copy(AValue, POSINISTR + 1, Length(AValue) - 2)
  else
    Result := AValue;
end;

function TRALStorageCSV.CSVParseDateTime(const AValue: StringRAL;
  var ADate: TDateTime): boolean;
var
  vSeconds: Double;
  vText: StringRAL;
begin
  Result := False;
  vText := StringRAL(Trim(string(CSVUnquote(AValue))));
  if vText = '' then
    Exit;

  case FFormatOptions.DateTimeFormat of
    // whole seconds, or with the decimals of the milliseconds (see RALStorageTypes)
    dtfUnix:
      begin
        Result := CSVTryFloat(vText, '.', RALInvariantFormat, vSeconds);
        if Result then
          ADate := RALUnixSecondsToDateTime(vSeconds);
      end;
    dtfISO8601:
      begin
        // the caller treats False as "not a date"
        Result := RALTryISO8601ToDateTime(vText, ADate);
      end;
    dtfCustom:
      Result := TryStrToDateTime(string(vText), ADate, CSVFormatSettings) or
        TryStrToDate(string(vText), ADate, CSVFormatSettings) or
        TryStrToTime(string(vText), ADate, CSVFormatSettings);
  end;
end;

function TRALStorageCSV.CSVFormatStream(AValue: TStream): StringRAL;
begin
  Result := '"' + TRALBase64.Encode(AValue) + '"';
end;

{ The text whole, line breaks included - RFC 4180 lets them sit inside the
  quotes, and ReadLine keeps them there. One pass over the bytes, a doubled
  quote for each quote, into a string sized once }
function TRALStorageCSV.CSVFormatMemo(AValue: StringRAL): StringRAL;
var
  vInt, vOut, vQuotes: IntegerRAL;
begin
  Result := '';
  vQuotes := 0;
  for vInt := POSINISTR to RALHighStr(AValue) do
    if AValue[vInt] = '"' then
      Inc(vQuotes);
  SetLength(Result, Length(AValue) + vQuotes + 2);
  vOut := POSINISTR;
  Result[vOut] := '"';
  for vInt := POSINISTR to RALHighStr(AValue) do
  begin
    Inc(vOut);
    Result[vOut] := AValue[vInt];
    if AValue[vInt] = '"' then
    begin
      Inc(vOut);
      Result[vOut] := '"';
    end;
  end;
  Result[vOut + 1] := '"';
end;

{ As a memo: RFC 4180 lets line breaks and blanks sit inside the quotes, and
  ReadLine gives them back - dropping them changed the value }
function TRALStorageCSV.CSVFormatString(AValue: StringRAL): StringRAL;
begin
  Result := CSVFormatMemo(AValue);
end;

procedure TRALStorageCSV.LoadFromStream(ADataset: TDataSet; AStream: TStream);
begin
  { nothing read ahead from another stream counts, even one at the same address }
  FReadStream := nil;
  try
    ReadFields(ADataset, AStream);
    ReadRecords(ADataset, AStream);
  finally
    FReadStream := nil;
  end;
end;

procedure TRALStorageCSV.SaveToStream(ADataset: TDataSet; AStream: TStream);
const
  { as three bytes, not a dynamic array: one handed to an untyped const
    parameter is its pointer }
  UTF8BOM: array [0 .. 2] of Byte = ($EF, $BB, $BF);
begin
  if FUseUTF8BOM then
    AStream.Write(UTF8BOM[0], Length(UTF8BOM));
  WriteFields(ADataset, AStream);
  WriteRecords(ADataset, AStream);
end;

procedure TRALStorageCSV.WriteFields(ADataset: TDataSet; AStream: TStream);
var
  vFields, vName: StringRAL;
  vInt: IntegerRAL;
begin
  SetLength(FFieldNames, ADataset.FieldCount);
  SetLength(FFieldTypes, ADataset.FieldCount);

  vFields := '';
  for vInt := 0 to Pred(ADataset.FieldCount) do
  begin
    if vInt > 0 then
      vFields := vFields + StringRAL(FFormatOptions.FColumnSeparator);
    { a name holding the separator, a quote or a line break - an alias, which
      opensql takes from the SQL the client sends - split the header or ran
      into the records: it is quoted like a text value, which the reader
      already unquotes. Any other name goes as it always did }
    FFieldNames[vInt] := CharCaseValue(StringRAL(ADataset.Fields[vInt].FieldName));
    vName := FFieldNames[vInt];
    if (Pos(StringRAL(FFormatOptions.FColumnSeparator), vName) > 0) or
       (Pos(StringRAL('"'), vName) > 0) or (Pos(StringRAL(#13), vName) > 0) or
       (Pos(StringRAL(#10), vName) > 0) then
      vName := CSVFormatString(vName);
    vFields := vFields + vName;

    FFieldTypes[vInt] := TRALDB.FieldTypeToRALFieldType(ADataset.Fields[vInt].DataType);
  end;
  vFields := vFields + sLineBreak;

  WriteStringToStream(AStream, vFields);
end;

procedure TRALStorageCSV.WriteRecords(ADataset: TDataSet; AStream: TStream);
var
  vBookMark: TBookMark;
  vValue, vSeparator, vLineBreak: StringRAL;
  vInt: IntegerRAL;
  vMem: TStream;
  vSettings: TFormatSettings;
begin
  { each value goes straight into the stream: no line assembled first }
  vSeparator := StringRAL(FFormatOptions.ColumnSeparator);
  vLineBreak := StringRAL(sLineBreak);
  vSettings := CSVFormatSettings;
  vBookMark := BeginRecords(ADataset);
  try
    while not ADataset.EOF do
    begin
      for vInt := 0 to Pred(ADataset.FieldCount) do
      begin
        if vInt > 0 then
          WriteStringToStream(AStream, vSeparator);

        if ADataset.Fields[vInt].IsNull then
          Continue;
        case FFieldTypes[vInt] of
          sftShortInt, sftSmallInt, sftInteger, sftInt64, sftByte, sftWord, sftCardinal,
            sftQWord:
            vValue := StringRAL(ADataset.Fields[vInt].AsString);
          sftDouble:
            vValue := StringRAL(FloatToStr(ADataset.Fields[vInt].AsFloat, vSettings));
          // every digit, with the separator of the options as a float has
          sftBCD:
            vValue := StringRAL(BCDToStr(ADataset.Fields[vInt].AsBCD, vSettings));
          sftBoolean:
            vValue := CSVFormatBoolean(ADataset.Fields[vInt].AsBoolean);
          sftString:
            vValue := CSVFormatString(StringRAL(ADataset.Fields[vInt].AsWideString));
          sftBlob:
            begin
              vMem := TMemoryStream.Create;
              try
                TBlobField(ADataset.Fields[vInt]).SaveToStream(vMem);
                vValue := CSVFormatStream(vMem);
              finally
                vMem.Free
              end;
            end;
          sftMemo:
            vValue := CSVFormatMemo(StringRAL(ADataset.Fields[vInt].AsWideString));
          sftDateTime:
            vValue := CSVFormatDateTime(ADataset.Fields[vInt].AsDateTime);
        else
          vValue := '';
        end;
        WriteStringToStream(AStream, vValue);
      end;
      WriteStringToStream(AStream, vLineBreak);

      ADataset.Next;
    end;
  finally
    EndRecords(ADataset, vBookMark);
  end;
end;

procedure TRALStorageCSV.WriteStringToStream(AStream: TStream; AValue: StringRAL);
begin
  // the bytes where they are: no copy of the value per write
  if AValue <> '' then
    AStream.WriteBuffer(Pointer(AValue)^, Length(AValue));
end;

{ One CSV line, one value per entry. Quoted values keep their outer quotes so
  ReadFields can tell a quoted "123" (text) from a bare 123 (number); a doubled
  quote inside a quoted value comes back as a single one.

  The stream holds UTF-8 bytes and is read in blocks, kept between lines (a
  Char is two bytes on Delphi); the separator is FormatOptions.ColumnSeparator. }
function TRALStorageCSV.ReadLine(AStream: TStream): TRALCSVValues;
var
  vByte, vNext: Byte;
  vQuoted, vEnded: Boolean;
  vBytes: TBytes;
  vLen, vCount: IntegerRAL;
  vSep: Byte;
  vPos: Int64RAL;

  procedure PutByte(AByte: Byte);
  begin
    if vLen = Length(vBytes) then
      SetLength(vBytes, vLen * 2 + 64);
    vBytes[vLen] := AByte;
    Inc(vLen);
  end;

  procedure AddValue;
  begin
    if vCount = Length(Result) then
      SetLength(Result, vCount * 2 + 8);
    SetLength(Result[vCount], vLen);
    if vLen > 0 then
      Move(vBytes[0], Pointer(Result[vCount])^, vLen);
    Inc(vCount);
    vLen := 0;
  end;

begin
  Result := nil;
  vBytes := nil;
  vCount := 0;
  vQuoted := False;
  vEnded := False;
  vLen := 0;
  vSep := Ord(FFormatOptions.FColumnSeparator);

  { what was read ahead serves this line when the stream is still within it -
    where the last line ended, or back where ReadFields looked one line ahead;
    the stream itself stays past the block, where the next one is read }
  vPos := AStream.Position;
  if (FReadStream <> AStream) or (vPos < FReadStart) or (vPos > FReadStart + FReadCount) then
  begin
    FReadStream := AStream;
    FReadStart := vPos;
    FReadCount := 0;
    FReadIndex := 0;
    if Length(FReadBuffer) = 0 then
      SetLength(FReadBuffer, RALWorkBufferSize(AStream));
  end
  else
  begin
    FReadIndex := vPos - FReadStart;
    AStream.Position := FReadStart + FReadCount;
  end;
  try
    while NextByte(AStream, vByte) do
    begin
      if vByte = Ord('"') then
      begin
        if vQuoted and NextByte(AStream, vNext) then
        begin
          if vNext = Ord('"') then
          begin
            PutByte(vNext);
            Continue;
          end;
          Dec(FReadIndex);
        end;
        vQuoted := not vQuoted;
        PutByte(vByte);
      end
      else if (vByte = vSep) and (not vQuoted) then
        AddValue
      else if ((vByte = 13) or (vByte = 10)) and (not vQuoted) then
      begin
        // windows ends the line with CR LF: swallow the LF. mac ends with a
        // bare CR: give the next byte back
        if (vByte = 13) and NextByte(AStream, vNext) and (vNext <> 10) then
          Dec(FReadIndex);
        AddValue;
        vEnded := True;
        Break;
      end
      else
        PutByte(vByte);
    end;

    // last line of a file that does not end with a line break
    if (not vEnded) and ((vLen > 0) or (vCount > 0)) then
      AddValue;
  finally
    AStream.Position := FReadStart + FReadIndex;
  end;
  SetLength(Result, vCount);
end;

function TRALStorageCSV.NextByte(AStream: TStream; out AByte: Byte): boolean;
begin
  if FReadIndex >= FReadCount then
  begin
    Inc(FReadStart, FReadCount);
    FReadIndex := 0;
    FReadCount := AStream.Read(FReadBuffer[0], Length(FReadBuffer));
    if FReadCount <= 0 then
    begin
      FReadCount := 0;
      Result := False;
      Exit;
    end;
  end;
  AByte := FReadBuffer[FReadIndex];
  Inc(FReadIndex);
  Result := True;
end;

procedure TRALStorageCSV.ReadFields(ADataset: TDataSet; AStream: TStream);
var
  vLine1, vLine2: TRALCSVValues;
  vInt, vSize: IntegerRAL;
  vInt64: Int64RAL;
  vFloat: Double;
  vDate: TDateTime;
  vName, vValue: StringRAL;
  vField: TField;
  vType: TFieldType;
  vFormat: TFormatSettings;
  vBOM: array [0 .. 2] of Byte;
begin
  if ADataset.Active then
    ADataset.Close;

  ADataset.FieldDefs.Clear;

  // the writer may put a UTF-8 BOM first; left in, it would be part of the
  // first field name
  vInt64 := AStream.Position;
  if (AStream.Read(vBOM[0], 3) <> 3) or (vBOM[0] <> $EF) or (vBOM[1] <> $BB) or
     (vBOM[2] <> $BF) then
    AStream.Position := vInt64;

  // capturando cabecalho
  vLine1 := ReadLine(AStream);
  vInt64 := AStream.Position;

  // capturando primeira linha de valores
  vLine2 := ReadLine(AStream);
  AStream.Position := vInt64;

  vFormat := CSVFormatSettings;

  SetLength(FFieldNames, Length(vLine1));
  SetLength(FFieldTypes, Length(vLine1));
  SetLength(FFoundFields, Length(vLine1));

  for vInt := 0 to High(vLine1) do
  begin
    vName := CSVUnquote(RALTrim(vLine1[vInt]));
    vField := ADataset.Fields.FindField(string(vName));
    if vField <> nil then
    begin
      vType := vField.DataType;
      vSize := vField.Size;
    end
    else
    begin
      // CSV carries no schema: the type is guessed from the first value.
      // The writer quotes text, dates and blobs and leaves numbers and
      // booleans bare, so the quotes are the first thing to look at
      if vInt < Length(vLine2) then
        vValue := RALTrim(vLine2[vInt])
      else
        vValue := '';
      vSize := 0;
      { text gets the wide types the other readers build: an ftString is
        ANSI on Delphi, and lost what CP_ACP has no place for }
      if CSVIsQuoted(vValue) then
      begin
        if (FFormatOptions.DateTimeFormat <> dtfUnix) and
           CSVParseDateTime(vValue, vDate) then
          vType := ftDateTime
        else if Length(vValue) - 2 > 255 then
          vType := ftWideMemo
        else
        begin
          vType := ftWideString;
          vSize := 255;
        end;
      end
      else if (vValue = FFormatOptions.BoolTrueStr) or
              (vValue = FFormatOptions.BoolFalseStr) then
      begin
        vType := ftBoolean;
      end
      else if TryStrToInt64(string(vValue), vInt64) then
      begin
        vType := ftLargeInt;
      end
      else if CSVTryFloat(vValue, FFormatOptions.DecimalSeparator, vFormat, vFloat) then
      begin
        vType := ftFloat;
      end
      else
      begin
        vType := ftWideString;
        vSize := 255;
      end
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

    for vSize := 0 to High(vLine1) do
    begin
      if RALSameName(vName, FFieldNames[vSize]) then
      begin
        FFoundFields[vSize] := ADataset.Fields[vInt];
        Break;
      end;
    end;
  end;
end;

procedure TRALStorageCSV.ReadRecords(ADataset: TDataSet; AStream: TStream);
var
  vLine: TRALCSVValues;
  vInt: IntegerRAL;
  vValue: StringRAL;
  vFormat: TFormatSettings;
  vInt64: Int64RAL;
  vFloat: Double;
  vBcd: TBcd;
  vDate: TDateTime;
begin
  vFormat := CSVFormatSettings;

  ADataset.DisableControls;
  LiftReadOnly;
  try
    while AStream.Position < AStream.Size do
    begin
      vLine := ReadLine(AStream);
      // a blank line (typically the trailing line break) is not a record
      if (Length(vLine) = 0) or ((Length(vLine) = 1) and (RALTrim(vLine[0]) = '')) then
        Continue;

      ADataset.Append;
      for vInt := 0 to High(vLine) do
      begin
        if vInt > High(FFoundFields) then
          Break;
        vValue := RALTrim(vLine[vInt]);
        // an empty value is a null; a quoted empty value is an empty string
        if (vValue = '') or (FFoundFields[vInt] = nil) then
          Continue;

        case FFieldTypes[vInt] of
          sftShortInt, sftSmallInt, sftInteger, sftInt64, sftByte, sftWord,
            sftCardinal, sftQWord:
            if TryStrToInt64(string(CSVUnquote(vValue)), vInt64) then
              ReadFieldInt64(FFoundFields[vInt], vInt64);
          sftDouble:
            if CSVTryFloat(CSVUnquote(vValue), FFormatOptions.DecimalSeparator, vFormat,
              vFloat) then
              ReadFieldFloat(FFoundFields[vInt], vFloat);
          sftBCD:
            if TryStrToBCD(string(CSVUnquote(vValue)), vBcd, vFormat) then
              ReadFieldBCD(FFoundFields[vInt], vBcd);
          sftBoolean:
            ReadFieldBoolean(FFoundFields[vInt],
              RALSameName(CSVUnquote(vValue), FFormatOptions.BoolTrueStr));
          sftString, sftMemo:
            ReadFieldString(FFoundFields[vInt], CSVUnquote(vValue));
          sftBlob:
            ReadFieldStream(FFoundFields[vInt], CSVUnquote(vValue));
          sftDateTime:
            if CSVParseDateTime(vValue, vDate) then
              ReadFieldDateTime(FFoundFields[vInt], vDate)
            else
              ReadFieldDateTime(FFoundFields[vInt], CSVUnquote(vValue));
        end;
      end;
      ADataset.Post;
      RALStoragePosted(ADataset);
    end;
  finally
    RestoreReadOnly;
    ADataset.EnableControls;
  end;
end;

{ TRALCSVFormatOptions }

procedure TRALCSVFormatOptions.AssignTo(ADest: TPersistent);
begin
  if ADest is TRALCSVFormatOptions then
  begin
    TRALCSVFormatOptions(ADest).DateTimeFormat := FDateTimeFormat;
    TRALCSVFormatOptions(ADest).CustomDateFormat := FCustomDateFormat;
    TRALCSVFormatOptions(ADest).CustomTimeFormat := FCustomTimeFormat;
    TRALCSVFormatOptions(ADest).DecimalSeparator := FDecimalSeparator;
    TRALCSVFormatOptions(ADest).ThousandSeparator := FThousandSeparator;
    TRALCSVFormatOptions(ADest).ColumnSeparator := FColumnSeparator;
    TRALCSVFormatOptions(ADest).BoolFalseStr := FBoolFalseStr;
    TRALCSVFormatOptions(ADest).BoolTrueStr := FBoolTrueStr;
  end;
end;

constructor TRALCSVFormatOptions.Create;
begin
  FDateTimeFormat := dtfISO8601;
  FCustomDateFormat := 'dd/mm/yyyy';
  FCustomTimeFormat := 'hh:nn:ss.zzz';
  FDecimalSeparator := ',';
  FThousandSeparator := '.';
  FColumnSeparator := ';';
  FBoolFalseStr := 'False';
  FBoolTrueStr := 'True';
end;

procedure TRALCSVFormatOptions.LoadPropsFromStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  FBoolFalseStr := AWriter.ReadString;
  FBoolTrueStr := AWriter.ReadString;
  FColumnSeparator := AWriter.ReadChar;
  { a byte of the request body, and every case over it covers all three
    members - the shape in which FPC jumped out of its table for a
    TRALFieldType past the last one (see TRALBinaryWriter.ReadEnum) }
  FDateTimeFormat:= TRALDateTimeFormat(AWriter.ReadEnum(Ord(High(TRALDateTimeFormat))));
  if FDateTimeFormat = dtfCustom then
  begin
    FCustomDateFormat := AWriter.ReadString;
    FCustomTimeFormat := AWriter.ReadString;
  end;
  FDecimalSeparator := AWriter.ReadChar;
  FThousandSeparator := AWriter.ReadChar;
end;

procedure TRALCSVFormatOptions.SavePropsToStream(AWriter: TRALBinaryWriter);
begin
  inherited;
  AWriter.WriteString(FBoolFalseStr);
  AWriter.WriteString(FBoolTrueStr);
  AWriter.WriteChar(FColumnSeparator);
  AWriter.WriteByte(Ord(FDateTimeFormat));
  if FDateTimeFormat = dtfCustom then
  begin
    AWriter.WriteString(FCustomDateFormat);
    AWriter.WriteString(FCustomTimeFormat);
  end;
  AWriter.WriteChar(FDecimalSeparator);
  AWriter.WriteChar(FThousandSeparator);
end;

initialization
  RegisterClass(TRALStorageCSVLink);
  RegisterStorageLink(rsfCSV, TRALStorageCSVLink);

finalization
  UnregisterStorageLink(TRALStorageCSVLink);

end.
