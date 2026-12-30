/// The BSON storage: datasets saved to and loaded from BSON.
unit RALStorageBSON;

interface

uses
  Classes, SysUtils, DB, DateUtils, Math,
  RALBSON, RALJson, RALExceptions, RALErrorCodes, RALTypes, RALStorage,
  RALTools, RALMIMETypes, RALStorageTypes, RALBase64;

type

  /// Writes and reads a dataset as BSON.
  TRALStorageBSON = class(TRALStorage)
  protected
    /// Builds the fields of ADataset from the document.
    procedure ReadFields(ADataset : TDataSet; ADocument : TRALJSONObject);
    /// Appends the records of the document to ADataset.
    procedure ReadRecords(ADataset : TDataSet; ADocument : TRALJSONObject);
    /// Writes the field definitions of ADataset, the 'fd' array of the root.
    procedure WriteFields(ADataset : TDataSet; AWriter : TRALBSONStreamWriter);
    { Writes the records of ADataset, the 'rc' array of the root, one at a
      time: nothing of a record is kept once it is written. }
    procedure WriteRecords(ADataset : TDataSet; AWriter : TRALBSONStreamWriter);
  public
    procedure LoadFromStream(ADataset : TDataSet; AStream : TStream); override;
    { Writes ADataset as BSON straight into AStream, record by record: memory
      stays the same whatever the size of the dataset (see
      TRALBSONStreamWriter for a stream that cannot seek). }
    procedure SaveToStream(ADataset : TDataSet; AStream : TStream); override;
  end;

  /// The storage link of the BSON format.
  TRALStorageBSONLink = class(TRALStorageLink)
  protected
    function GetContentType: StringRAL; override;
  public
    constructor Create(AOwner: TComponent); override;

    function GetStorage : TRALStorage; override;
  end;

implementation

/// AValue as an array; raises for anything else.
function StorageArray(AValue: TRALJSON): TRALJSONArray;
begin
  if (AValue = nil) or (AValue.Kind <> rjkArray) then
    raise ERALException.Create(ecStorageInvalidBinary);
  Result := AValue.AsArray;
end;

{ Writes AValue as a BSON double. A zero goes as +0: the tree this writer
  replaced wrote a double through its text, where -0 lost its sign, and the
  bytes stay those it wrote. }
procedure WriteStorageDouble(AWriter: TRALBSONStreamWriter; AValue: Double);
var
  vBits: UInt64;
begin
  // by its bits: comparing a NaN raises on FPC
  Move(AValue, vBits, SizeOf(vBits));
  if vBits = UInt64($8000000000000000) then
    AValue := 0;
  AWriter.WriteDouble('', AValue);
end;

/// A double read from a number or its extended JSON.
function StorageDouble(AValue: TRALJSON): Double;
var
  vText: StringRAL;
begin
  if AValue.Kind <> rjkObject then
  begin
    Result := AValue.AsNumber;
    Exit;
  end;
  vText := AValue.AsObject.Get('$numberDouble').AsString;
  if vText = 'NaN' then
    Result := NaN
  else if vText = 'Infinity' then
    Result := Infinity
  else if vText = '-Infinity' then
    Result := -Infinity
  else
    raise ERALException.Create(ecStorageInvalidBinary);
end;

{ TRALStorageBSON }

procedure TRALStorageBSON.WriteFields(ADataset: TDataSet; AWriter: TRALBSONStreamWriter);
var
  vInt: IntegerRAL;
  vType: TRALFieldType;
begin
  SetLength(FFieldTypes, ADataset.FieldCount);

  // each field is [name, type, flags, size], and a decimal adds its precision
  AWriter.BeginArray('fd');
  for vInt := 0 to Pred(ADataset.FieldCount) do
  begin
    AWriter.BeginArray('');
    AWriter.WriteString('', CharCaseValue(StringRAL(ADataset.Fields[vInt].FieldName)));

    vType := TRALDB.FieldTypeToRALFieldType(ADataset.Fields[vInt].DataType);
    AWriter.WriteInt32('', Ord(vType));
    FFieldTypes[vInt] := vType;

    AWriter.WriteInt32('', TRALDB.GetFieldProviderFlags(ADataset.Fields[vInt]));
    AWriter.WriteInt32('', ADataset.Fields[vInt].Size);

    // a decimal also says its precision - Size is its scale (see RALStorageBIN)
    if vType = sftBCD then
      AWriter.WriteInt32('', RALFieldPrecision(ADataset.Fields[vInt]));
    AWriter.EndDocument;
  end;
  AWriter.EndDocument;
end;

procedure TRALStorageBSON.WriteRecords(ADataset: TDataSet; AWriter: TRALBSONStreamWriter);
var
  vInt : IntegerRAL;
  vBookMark: TBookMark;
  vMem : TStream;
begin
  AWriter.BeginArray('rc');

  ADataset.DisableControls;
  vBookMark := nil;
  try

    if not ADataset.IsUniDirectional then
    begin
      vBookMark := ADataset.GetBookmark;
      ADataset.First;
    end;

    while not(ADataset.Eof) do
    begin
      AWriter.BeginArray('');
      for vInt := 0 to Pred(ADataset.FieldCount) do
      begin
        if not ADataset.Fields[vInt].IsNull then
        begin
          case FFieldTypes[vInt] of
            sftShortInt,
            sftSmallInt,
            sftInteger,
            sftByte,
            sftWord     : AWriter.WriteInt32('', ADataset.Fields[vInt].AsInteger);
            sftCardinal,
            sftInt64,
            sftQWord    : AWriter.WriteInt64('', ADataset.Fields[vInt].AsLargeInt);
            sftDouble   : WriteStorageDouble(AWriter, ADataset.Fields[vInt].AsFloat);
            sftBoolean  : AWriter.WriteBoolean('', ADataset.Fields[vInt].AsBoolean);
            sftString,
            sftMemo     : AWriter.WriteString('', StringRAL(ADataset.Fields[vInt].AsString));
            sftBlob     : begin
              vMem := TMemoryStream.Create;
              try
                TBlobField(ADataset.Fields[vInt]).SaveToStream(vMem);
                AWriter.WriteString('', TRALBase64.Encode(vMem));
              finally
                FreeAndNil(vMem);
              end;
            end;
            { Older RAL versions store date values as Unix seconds. Keep that
              layout in legacy mode; otherwise preserve the full TDateTime. }
            sftDateTime : if RALLegacyWire then
                            AWriter.WriteUTCDateTime('', DateTimeToUnix(ADataset.Fields[vInt].AsDateTime))
                          else
                            WriteStorageDouble(AWriter, ADataset.Fields[vInt].AsDateTime);
            sftBCD      : AWriter.WriteString('', RALBCDToText(ADataset.Fields[vInt].AsBCD));
          end;
        end
        else
          AWriter.WriteNull('');
      end;
      AWriter.EndDocument;
      ADataset.Next;
    end;

    if vBookMark <> nil then
      ADataset.GotoBookmark(vBookMark);
  finally
    if vBookMark <> nil then
      ADataset.FreeBookmark(vBookMark);
    ADataset.EnableControls;
  end;
  AWriter.EndDocument;
end;

procedure TRALStorageBSON.ReadFields(ADataset: TDataSet; ADocument: TRALJSONObject);
var
  vInt, vSize: IntegerRAL;
  vFields, vItemField : TRALJSONArray;
  vName: StringRAL;
  vType: TFieldType;
  vTypeOrd: IntegerRAL;
  vSizeValue: Int64RAL;
  vFlags: TBytes;
  vField: TFieldDef;
begin
  if ADataset.Active then
    ADataset.Close;

  ADataset.FieldDefs.Clear;

  // Validate the arrays received over the wire before reading their items.
  vFields := StorageArray(ADocument.Get('fd'));
  if vFields = nil then
    raise ERALException.Create(ecStorageInvalidBinary);

  SetLength(FFieldNames, vFields.Count);
  SetLength(FFieldTypes, vFields.Count);
  SetLength(FFoundFields, vFields.Count);
  SetLength(vFlags, vFields.Count);

  for vInt := 0 to Pred(vFields.Count) do
  begin
    // a field is [name, type, flags, size], and a decimal adds its precision
    vItemField := StorageArray(vFields[vInt]);
    if (vItemField = nil) or (vItemField.Count < 4) then
      raise ERALException.Create(ecStorageInvalidBinary);

    vName := vItemField[0].AsString;
    FFieldNames[vInt] := vName;

    // checked before it becomes an enum - see RALStorageBIN
    vTypeOrd := vItemField[1].AsInt64;
    if not RALIsFieldTypeOrdinal(vTypeOrd) then
      raise ERALException.Create(ecStorageInvalidBinary);
    FFieldTypes[vInt] := TRALFieldType(vTypeOrd);
    vType := TRALDB.RALFieldTypeToFieldType(FFieldTypes[vInt]);

    vFlags[vInt] := vItemField[2].AsInt64;
    // the size too, before a memtable reserves it in every record
    vSizeValue := vItemField[3].AsInt64;
    if not RALIsFieldSize(FFieldTypes[vInt], vSizeValue) then
      raise ERALException.Create(ecStorageInvalidBinary);
    vSize := vSizeValue;

    vField := ADataset.FieldDefs.AddFieldDef;
    vField.Name := string(vName);
    vField.DataType := vType;

    if FFieldTypes[vInt] in [sftString, sftBCD] then
      vField.Size := vSize
    else
      vField.Size := 0;

    if (FFieldTypes[vInt] = sftDouble) and (vSize > 0) then
      vField.Precision := vSize;

    if FFieldTypes[vInt] = sftBCD then
    begin
      if vItemField.Count < 5 then
        raise ERALException.Create(ecStorageInvalidBinary);
      vField.Precision := RALDecimalPrecision(vItemField[4].AsInt64);
    end;

    if vFlags[vInt] and 1 > 0 then
      vField.Attributes := vField.Attributes + [faReadonly];

    vField.Required := vFlags[vInt] and 2 > 0;
    if vFlags[vInt] and 2 > 0 then
      vField.Attributes := vField.Attributes + [faRequired];

    FFoundFields[vInt] := nil;
  end;

  RALStorageOpen(ADataset);

  // the fields may be loaded already, and FieldDefs is not reliable then
  for vInt := 0 to Pred(ADataset.FieldCount) do
  begin
    vName := StringRAL(ADataset.Fields[vInt].FieldName);

    for vSize := 0 to Pred(vFields.Count) do
    begin
      if RALSameName(vName, FFieldNames[vSize]) then
      begin
        FFoundFields[vSize] := ADataset.Fields[vInt];
        Break;
      end;
    end;
  end;
end;

procedure TRALStorageBSON.ReadRecords(ADataset: TDataSet;
  ADocument: TRALJSONObject);
var
  vRecords, vRecord: TRALJSONArray;
  vItem: TRALJSON;
  vInt1, vInt2, vCount: IntegerRAL;
  vBookMark: TBookMark;
begin
  vRecords := StorageArray(ADocument.Get('rc'));
  if vRecords = nil then
    raise ERALException.Create(ecStorageInvalidBinary);

  ADataset.DisableControls;
  LiftReadOnly;
  vBookMark := nil;
  try
    if not ADataset.IsUniDirectional then
    begin
      vBookMark := ADataset.GetBookmark;
      ADataset.First;
    end;

    // the array is zero-based: starting at 1 silently dropped the first record
    for vInt1 := 0 to Pred(vRecords.Count) do
    begin
      vRecord := StorageArray(vRecords[vInt1]);
      if vRecord = nil then
        raise ERALException.Create(ecStorageInvalidBinary);

      { values go by position, and only as far as there are fields: a record
        with more values indexed past FFieldTypes }
      vCount := vRecord.Count;
      if vCount > Length(FFieldTypes) then
        vCount := Length(FFieldTypes);

      ADataset.Append;
      for vInt2 := 0 to Pred(vCount) do
      begin
        vItem := vRecord[vInt2];
        if vItem.IsNull then
          Continue;

        case FFieldTypes[vInt2] of
          sftShortInt,
          sftSmallInt,
          sftInteger,
          sftByte,
          sftWord     : ReadFieldInteger(FFoundFields[vInt2], vItem.AsInt64);
          sftCardinal,
          sftInt64,
          sftQWord    : ReadFieldInt64(FFoundFields[vInt2], vItem.AsInt64);
          sftDouble   : ReadFieldFloat(FFoundFields[vInt2], StorageDouble(vItem));
          sftBoolean  : if vItem.Kind = rjkBoolean then
                          ReadFieldBoolean(FFoundFields[vInt2], vItem.AsBoolean);
          sftString,
          sftMemo     : ReadFieldString(FFoundFields[vInt2], vItem.AsString);
          sftBlob     : ReadFieldStream(FFoundFields[vInt2], vItem.AsString);
          // Legacy kxBSON dates carry seconds, despite BSON specifying milliseconds.
          sftDateTime : if vItem.Kind = rjkObject then
                          ReadFieldDateTime(FFoundFields[vInt2],
                            UnixToDateTime(vItem.AsObject.Get('$date').AsObject.Get('$numberLong').AsInt64))
                        else if vItem.Kind = rjkNumber then
                          ReadFieldDateTime(FFoundFields[vInt2], TDateTime(vItem.AsNumber));
          sftBCD      : ReadFieldBCD(FFoundFields[vInt2], RALTextToBCD(vItem.AsString));
        end;
      end;
      ADataset.Post;
    end;

    if vBookMark <> nil then
      ADataset.GotoBookmark(vBookMark);
  finally
    { in a finally: a record that fails must not leave the read-only fields
      writable, the controls disabled and the bookmark allocated }
    if vBookMark <> nil then
      ADataset.FreeBookmark(vBookMark);
    RestoreReadOnly;
    ADataset.EnableControls;
  end;
end;

procedure TRALStorageBSON.SaveToStream(ADataset: TDataSet; AStream: TStream);
var
  vWriter: TRALBSONStreamWriter;
begin
  vWriter := TRALBSONStreamWriter.Create(AStream);
  try
    vWriter.BeginDocument;
    WriteFields(ADataset, vWriter);
    WriteRecords(ADataset, vWriter);
    vWriter.EndDocument;
  finally
    vWriter.Free;
  end;
end;

procedure TRALStorageBSON.LoadFromStream(ADataset: TDataSet; AStream: TStream);
var
  vDocument: TRALJSON;
begin
  vDocument := TRALBSON.Parse(AStream, False, 0, RALBSONDefaultMaxDepth, False);
  try
    ReadFields(ADataset, vDocument.AsObject);
    ReadRecords(ADataset, vDocument.AsObject);
  finally
    FreeAndNil(vDocument);
  end;
end;

{ TRALStorageBSONLink }

constructor TRALStorageBSONLink.Create(AOwner: TComponent);
begin
  inherited;
  SetStorageFormat(rsfBSON);
end;

function TRALStorageBSONLink.GetContentType: StringRAL;
begin
  Result := rctAPPLICATIONBSON;
end;

function TRALStorageBSONLink.GetStorage: TRALStorage;
begin
  Result := TRALStorageBSON.Create;
  Result.FieldCharCase := FieldCharCase;
end;

initialization
  RegisterClass(TRALStorageBSONLink);
  RegisterStorageLink(rsfBSON, TRALStorageBSONLink);

finalization
  UnregisterStorageLink(TRALStorageBSONLink);

end.

