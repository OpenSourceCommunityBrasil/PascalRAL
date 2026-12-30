(* Tables of a TRALDBModule as GraphQL types: TRALGraphQLDBBinding adds to a
  TRALGraphQLModule a type per table and two Query fields: a list and one row
  by key. The SQL uses params and every name is checked against the catalog. *)
unit RALGraphQLDB;

{$I ..\..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, Contnrs, DB,
  RALTypes, RALTools, RALCustomObjects, RALJson, RALRequest, RALDBBase, RALDBModule,
  RALDBCatalog, RALDBFilter, RALGraphQLExecutor, RALGraphQLModule;

const
  /// TRALGraphQLDBBinding.MaxRows when nobody says otherwise.
  RALGraphQLDBDefaultMaxRows = 100;

type
  { Puts the tables of Tables of DBModule in the schema of Module: a type with the
    exposed columns (Fields, HiddenFields), and in Query a list field (limit,
    offset, orderBy, a filter per column) and a field by key, which only Roles
    may read. The catalog is read when the schema is built. }
  TRALGraphQLDBBinding = class(TRALGraphQLContributor)
  private
    FDBModule: TRALDBModule;
    FFields: TStrings;
    FHiddenFields: TStrings;
    FMaxRows: IntegerRAL;
    FModule: TRALGraphQLModule;
    { The fields ContributeSDL made (TRALGraphQLDBTable), until ContributeResolvers
      gives them to the schema, which frees them when it goes: a request still
      running on a replaced schema keeps reading its own. }
    FPending: TObjectList;
    FRoles: StringRAL;
    FTableNames: TStrings;

    /// Whether the request of AInfo may read the tables (Roles); fails the field when not.
    function Allowed(AInfo: TRALGraphQLResolve): boolean;
    /// Whether the column AColumn of ATable is exposed (Fields, HiddenFields).
    function Exposed(const ATable, AColumn: StringRAL): boolean;
    /// Resolves a list field: reads the rows of the table as a JSON array.
    procedure ResolveList(AInfo: TRALGraphQLResolve);
    /// Resolves a single-row field by its key.
    procedure ResolveOne(AInfo: TRALGraphQLResolve);
    procedure SetDBModule(const AValue: TRALDBModule);
    procedure SetFields(const AValue: TStrings);
    procedure SetHiddenFields(const AValue: TStrings);
    procedure SetModule(const AValue: TRALGraphQLModule);
    procedure SetTableNames(const AValue: TStrings);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure ContributeResolvers(ASchema: TRALGraphQLSchema); override;
    procedure ContributeSDL(ASDL: TStrings); override;
  published
    /// The database (driver and pool).
    property DBModule: TRALDBModule read FDBModule write SetDBModule;
    { The columns exposed, one per line: "table.column", or "column" for every
      table; a table none of them names exposes all but HiddenFields. }
    property Fields: TStrings read FFields write SetFields;
    { Columns never exposed (no field, no filter, no order, not even selected),
      one per line: "table.column", or "column" for every table. }
    property HiddenFields: TStrings read FHiddenFields write SetHiddenFields;
    /// Default and largest limit of a list field.
    property MaxRows: IntegerRAL read FMaxRows write FMaxRows default RALGraphQLDBDefaultMaxRows;
    /// The GraphQL module that gets the types.
    property Module: TRALGraphQLModule read FModule write SetModule;
    { Roles that may read the tables (any of them, separated by commas); empty is
      everyone. A request without them gets an error in those fields; several
      bindings give several tables different roles. }
    property Roles: StringRAL read FRoles write FRoles;
    /// The tables: "table" or "table=TypeName".
    property Tables: TStrings read FTableNames write SetTableNames;
  end;

/// The rows of ADataset (from where it is to the end) as a JSON array of objects.
function RALGraphQLRows(ADataset: TDataSet): TRALJSONArray;

implementation

type
  /// A Query field made of a table: its list or its field of one row.
  TRALGraphQLDBTable = class
  public
    /// The exposed columns of the list field (TRALDBColumnInfo of Info).
    Columns: TList;
    /// The Query field.
    FieldName: StringRAL;
    /// Catalog of the table; owned by the list field, nil in the field of one row.
    Info: TRALDBTableInfo;
    /// Is the list field (else the field of one row).
    IsList: boolean;
    /// The key column of the field of one row.
    KeyColumn: StringRAL;
    /// The list field of the table, whose Info the field of one row reads.
    List: TRALGraphQLDBTable;
    /// The exposed columns quoted for the select of the list field.
    SelectList: StringRAL;

    constructor Create;
    destructor Destroy; override;

    /// The exposed column AName (any case), or nil.
    function Column(const AName: StringRAL): TRALDBColumnInfo;
  end;

constructor TRALGraphQLDBTable.Create;
begin
  inherited Create;
  Columns := TList.Create;
end;

function TRALGraphQLDBTable.Column(const AName: StringRAL): TRALDBColumnInfo;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to Columns.Count - 1 do
  begin
    Result := TRALDBColumnInfo(Columns[vInt]);
    if RALSameName(Result.Name, AName) then
      Exit;
  end;
  Result := nil;
end;

destructor TRALGraphQLDBTable.Destroy;
begin
  FreeAndNil(Columns);
  FreeAndNil(Info);
  inherited Destroy;
end;

/// Whether AList has "ATable.AColumn" or "AColumn" (names compared without case).
function Lists(AList: TStrings; const ATable, AColumn: StringRAL): boolean;
var
  vInt: IntegerRAL;
  vItem: StringRAL;
begin
  Result := True;
  for vInt := 0 to AList.Count - 1 do
  begin
    vItem := RALTrim(StringRAL(AList[vInt]));
    if RALSameName(vItem, AColumn) or RALSameName(vItem, ATable + '.' + AColumn) then
      Exit;
  end;
  Result := False;
end;

/// Whether AName can be a GraphQL name.
function IsGraphQLName(const AName: StringRAL): boolean;
var
  vInt: IntegerRAL;
begin
  Result := (AName <> '') and (AnsiChar(AName[1]) in ['_', 'a'..'z', 'A'..'Z']) and (Copy(AName, 1, 2) <> '__');
  if Result then
    for vInt := 2 to Length(AName) do
      if not (AnsiChar(AName[vInt]) in ['_', 'a'..'z', 'A'..'Z', '0'..'9']) then
      begin
        Result := False;
        Exit;
      end;
end;

/// The GraphQL scalar of a column.
function ScalarOf(AColumn: TRALDBColumnInfo): StringRAL;
begin
  if AColumn.IsKey then
    Result := 'ID'
  else
    case AColumn.DataType of
      ftSmallint, ftInteger, ftWord, ftAutoInc:
        Result := 'Int';
      ftFloat, ftCurrency, ftBCD, ftFMTBcd, ftLargeint:
        Result := 'Float';
      {$IF DECLARED(ftShortint)}
      ftShortint, ftByte:
        Result := 'Int';
      ftExtended, ftSingle, ftLongWord:
        Result := 'Float';
      {$IFEND}
      ftBoolean:
        Result := 'Boolean';
    else
      Result := 'String';
    end;
end;

/// Returns the text with its first letter in lower case.
function LowerFirst(const AText: StringRAL): StringRAL;
begin
  Result := AText;
  if (Result <> '') and (AnsiChar(Result[1]) in ['A'..'Z']) then
    Result[1] := AnsiChar(Ord(Result[1]) + 32);
end;

/// Returns the text with its first letter in upper case.
function UpperFirst(const AText: StringRAL): StringRAL;
begin
  Result := AText;
  if (Result <> '') and (AnsiChar(Result[1]) in ['a'..'z']) then
    Result[1] := AnsiChar(Ord(Result[1]) - 32);
end;

function RALGraphQLRows(ADataset: TDataSet): TRALJSONArray;
var
  vRow: TRALJSONObject;
  vInt: IntegerRAL;
  vField: TField;
begin
  Result := TRALJSONArray.Create;
  while not ADataset.EOF do
  begin
    vRow := TRALJSONObject.Create;
    for vInt := 0 to ADataset.FieldCount - 1 do
    begin
      vField := ADataset.Fields[vInt];
      if vField.IsNull then
        vRow.Add(StringRAL(vField.FieldName))
      else
        case vField.DataType of
          ftSmallint, ftInteger, ftWord, ftAutoInc, ftLargeint{$IF DECLARED(ftShortint)}, ftShortint, ftByte,
          ftLongWord{$IFEND}:
            vRow.Add(StringRAL(vField.FieldName), TRALJSONNumber.Create(StringRAL(vField.AsString)));
          ftBCD, ftFMTBcd:
            // every digit: a Float of GraphQL is the text, not a Double of it
            vRow.Add(StringRAL(vField.FieldName), TRALJSONNumber.Create(RALDBDecimalText(vField)));
          ftFloat, ftCurrency{$IF DECLARED(ftShortint)}, ftExtended, ftSingle{$IFEND}:
            vRow.Add(StringRAL(vField.FieldName),
              TRALJSONNumber.Create(StringRAL(FloatToStr(vField.AsFloat, RALInvariantFormat))));
          ftBoolean:
            vRow.Add(StringRAL(vField.FieldName), vField.AsBoolean);
        else
          vRow.Add(StringRAL(vField.FieldName), StringRAL(vField.AsString));
        end;
    end;
    Result.Add(vRow);
    ADataset.Next;
  end;
end;

{ TRALGraphQLDBBinding }

constructor TRALGraphQLDBBinding.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FTableNames := TStringList.Create;
  FFields := TStringList.Create;
  FHiddenFields := TStringList.Create;
  FMaxRows := RALGraphQLDBDefaultMaxRows;
end;

destructor TRALGraphQLDBBinding.Destroy;
begin
  SetModule(nil);
  FreeAndNil(FPending);
  FreeAndNil(FTableNames);
  FreeAndNil(FFields);
  FreeAndNil(FHiddenFields);
  inherited Destroy;
end;

function TRALGraphQLDBBinding.Allowed(AInfo: TRALGraphQLResolve): boolean;
begin
  Result := (FRoles = '') or ((AInfo.Request is TRALRequest) and
    TRALRequest(AInfo.Request).Identity.HasRoles(FRoles, False));
  if not Result then
    AInfo.Fail('Not allowed to read "' + AInfo.FieldName + '".');
end;

function TRALGraphQLDBBinding.Exposed(const ATable, AColumn: StringRAL): boolean;
var
  vInt: IntegerRAL;
  vItem: StringRAL;
begin
  Result := not Lists(FHiddenFields, ATable, AColumn);
  if not Result or Lists(FFields, ATable, AColumn) then
    Exit;
  // not listed: hidden when Fields names any column of this table (or of every table)
  for vInt := 0 to FFields.Count - 1 do
  begin
    vItem := RALTrim(StringRAL(FFields[vInt]));
    if (vItem <> '') and ((Pos(StringRAL('.'), vItem) = 0) or
       RALSameName(Copy(vItem, 1, Length(ATable) + 1), ATable + '.')) then
    begin
      Result := False;
      Exit;
    end;
  end;
end;

procedure TRALGraphQLDBBinding.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if Operation = opRemove then
  begin
    if AComponent = FDBModule then
      FDBModule := nil;
    if AComponent = FModule then
      FModule := nil;
  end;
end;

procedure TRALGraphQLDBBinding.SetDBModule(const AValue: TRALDBModule);
begin
  if AValue = FDBModule then
    Exit;
  if FDBModule <> nil then
    FDBModule.RemoveFreeNotification(Self);
  FDBModule := AValue;
  if FDBModule <> nil then
    FDBModule.FreeNotification(Self);
  if FModule <> nil then
    FModule.Reload;
end;

procedure TRALGraphQLDBBinding.SetModule(const AValue: TRALGraphQLModule);
begin
  if AValue = FModule then
    Exit;
  if FModule <> nil then
  begin
    FModule.RemoveFreeNotification(Self);
    FModule.RemoveContributor(Self);
  end;
  FModule := AValue;
  if FModule <> nil then
  begin
    FModule.FreeNotification(Self);
    FModule.AddContributor(Self);
  end;
end;

procedure TRALGraphQLDBBinding.SetFields(const AValue: TStrings);
begin
  FFields.Assign(AValue);
end;

procedure TRALGraphQLDBBinding.SetHiddenFields(const AValue: TStrings);
begin
  FHiddenFields.Assign(AValue);
end;

procedure TRALGraphQLDBBinding.SetTableNames(const AValue: TStrings);
begin
  FTableNames.Assign(AValue);
end;

procedure TRALGraphQLDBBinding.ContributeSDL(ASDL: TStrings);
var
  vDB: TRALDBBase;
  vInt, vCol: IntegerRAL;
  vTable, vTypeName, vListField, vOneField, vSDL, vArgs, vKeyArg: StringRAL;
  vInfo: TRALDBTableInfo;
  vColumn: TRALDBColumnInfo;
  vEntry, vList: TRALGraphQLDBTable;
  vEntries: TObjectList;
  vDialect: TRALDBDialect;
begin
  // what a build that failed left: no schema has it, no request reads it
  FreeAndNil(FPending);
  if (FDBModule = nil) or (FTableNames.Count = 0) then
    Exit;
  vDialect := RALDBDialect(FDBModule.DatabaseType);
  vEntries := TObjectList.Create(True);
  vDB := FDBModule.AcquireDatabase(nil, nil);
  try
    for vInt := 0 to FTableNames.Count - 1 do
    begin
      vTable := StringRAL(Trim(FTableNames.Names[vInt]));
      vTypeName := StringRAL(Trim(FTableNames.ValueFromIndex[vInt]));
      if vTable = '' then
      begin
        vTable := StringRAL(Trim(FTableNames[vInt]));
        vTypeName := '';
      end;
      if vTable = '' then
        Continue;
      if vTypeName = '' then
        vTypeName := UpperFirst(vTable);
      vInfo := RALDBTableInfo(vDB, vTable);
      if vInfo = nil then
        raise Exception.Create('Table "' + string(vTable) + '" not found in the database.');
      vListField := LowerFirst(vTable);
      vOneField := LowerFirst(vTypeName);
      if vOneField = vListField then
        vOneField := vOneField + 'ById';
      if not IsGraphQLName(vTypeName) or not IsGraphQLName(vListField) then
      begin
        vInfo.Free;
        raise Exception.Create('Table "' + string(vTable) + '" has no valid GraphQL name.');
      end;
      vList := TRALGraphQLDBTable.Create;
      vEntries.Add(vList);
      vList.FieldName := vListField;
      vList.Info := vInfo;
      vList.IsList := True;
      // the type: a field per exposed column with a valid name; only those are selected
      vSDL := 'type ' + vTypeName + ' {';
      vArgs := '';
      vKeyArg := '';
      for vCol := 0 to vInfo.ColumnCount - 1 do
      begin
        vColumn := vInfo[vCol];
        if not IsGraphQLName(vColumn.Name) or not Exposed(vTable, vColumn.Name) then
          Continue;
        vList.Columns.Add(vColumn);
        if vList.SelectList <> '' then
          vList.SelectList := vList.SelectList + ', ';
        vList.SelectList := vList.SelectList + vDialect.Quote(vColumn.Name);
        vSDL := vSDL + ' ' + vColumn.Name + ': ' + ScalarOf(vColumn);
        // a key is never null, whatever the catalog says (SQLite's integer primary key)
        if (not vColumn.Nullable) or vColumn.IsKey then
          vSDL := vSDL + '!';
        vArgs := vArgs + ', ' + vColumn.Name + ': ' + ScalarOf(vColumn);
        if vColumn.IsKey and (vKeyArg = '') then
          vKeyArg := vColumn.Name;
      end;
      if vList.Columns.Count = 0 then
        raise Exception.Create('Table "' + string(vTable) + '" has no column to expose.');
      ASDL.Add(string(vSDL + ' }'));
      ASDL.Add(string('extend type Query { ' + vListField + '(limit: Int = ' +
        StringRAL(IntToStr(FMaxRows)) + ', offset: Int = 0, orderBy: String' + vArgs + '): [' +
        vTypeName + '!]!'));
      // a hidden key has no field of one row (vKeyArg is exposed or empty)
      if vKeyArg <> '' then
      begin
        ASDL.Add(string(' ' + vOneField + '(' + vKeyArg + ': ID!): ' + vTypeName));
        vEntry := TRALGraphQLDBTable.Create;
        vEntries.Add(vEntry);
        vEntry.FieldName := vOneField;
        vEntry.KeyColumn := vKeyArg;
        vEntry.List := vList;
      end;
      ASDL.Add('}');
    end;
    FPending := vEntries;
    vEntries := nil;
  finally
    vEntries.Free;
    FDBModule.ReleaseDatabase(vDB);
  end;
end;

procedure TRALGraphQLDBBinding.ContributeResolvers(ASchema: TRALGraphQLSchema);
var
  vInt: IntegerRAL;
  vEntry: TRALGraphQLDBTable;
begin
  if FPending = nil then
    Exit;
  for vInt := 0 to FPending.Count - 1 do
  begin
    vEntry := TRALGraphQLDBTable(FPending[vInt]);
    if vEntry.IsList then
      ASchema.SetResolver('Query', vEntry.FieldName, {$IFDEF FPC}@{$ENDIF}ResolveList, vEntry)
    else
      ASchema.SetResolver('Query', vEntry.FieldName, {$IFDEF FPC}@{$ENDIF}ResolveOne, vEntry);
  end;
  // the schema frees them: a request still on it after a rebuild reads them safely
  ASchema.Keep(FPending);
  FPending := nil;
end;

/// Sets AParam from AValue (a JSON scalar) for the column AColumn.
procedure SetParam(AParam: TParam; AValue: TRALJSON; AColumn: TRALDBColumnInfo);
begin
  case AValue.Kind of
    rjkNumber:
      if (AColumn <> nil) and (AColumn.DataType in [ftBCD, ftFMTBcd]) then
        // a decimal column takes the digits as they came
        RALDBSetParamValue(AParam, AColumn, TRALJSONNumber(AValue).Value)
      else if Frac(AValue.AsNumber) = 0 then
      begin
        AParam.DataType := ftLargeint;
        AParam.Value := AValue.AsInteger;
      end
      else
      begin
        AParam.DataType := ftFloat;
        AParam.AsFloat := AValue.AsNumber;
      end;
    rjkBoolean:
      begin
        AParam.DataType := ftBoolean;
        AParam.AsBoolean := AValue.AsBoolean;
      end;
  else
    // a key column of a number type takes the ID text as a number
    if (AColumn <> nil) and (AColumn.DataType in [ftSmallint, ftInteger, ftWord, ftAutoInc, ftLargeint]) and
       (StrToInt64Def(string(AValue.AsString), Low(Int64)) <> Low(Int64)) then
    begin
      AParam.DataType := ftLargeint;
      AParam.Value := StrToInt64(string(AValue.AsString));
    end
    else
    begin
      AParam.DataType := ftString;
      AParam.AsString := string(AValue.AsString);
    end;
  end;
end;

/// Runs ASQL with AParams on the binding's database and answers the rows.
procedure RunQuery(AModule: TRALDBModule; AInfo: TRALGraphQLResolve; const ASQL: StringRAL;
  AParams: TParams; AOne: boolean);
var
  vDB: TRALDBBase;
  vData: TDataSet;
  vRows: TRALJSONArray;
  vRequest: TRALRequest;
begin
  vRequest := nil;
  if AInfo.Request is TRALRequest then
    vRequest := TRALRequest(AInfo.Request);
  vDB := AModule.AcquireDatabase(vRequest, nil);
  try
    vData := vDB.OpenCompatible(ASQL, AParams);
    try
      vRows := RALGraphQLRows(vData);
    finally
      vData.Free;
    end;
  finally
    AModule.ReleaseDatabase(vDB);
  end;
  if not AOne then
    AInfo.ReturnValue(vRows)
  else
    try
      if vRows.Count > 0 then
        AInfo.ReturnJSON(vRows.Get(0).ToJSON);
    finally
      vRows.Free;
    end;
end;

procedure TRALGraphQLDBBinding.ResolveList(AInfo: TRALGraphQLResolve);
var
  vEntry: TRALGraphQLDBTable;
  vDialect: TRALDBDialect;
  vSQL, vWhere, vOrder, vColName, vDir: StringRAL;
  vParams: TParams;
  vInt: IntegerRAL;
  vColumn: TRALDBColumnInfo;
  vValue: TRALJSON;
  vLimit, vOffset: Int64RAL;
begin
  // the entry of the schema this request runs on, alive as long as that schema
  vEntry := TRALGraphQLDBTable(AInfo.Data);
  if (FDBModule = nil) or (vEntry = nil) then
  begin
    AInfo.Fail('No table for "' + AInfo.FieldName + '".');
    Exit;
  end;
  if not Allowed(AInfo) then
    Exit;
  vDialect := RALDBDialect(FDBModule.DatabaseType);
  vParams := TParams.Create;
  try
    vWhere := '';
    for vInt := 0 to vEntry.Columns.Count - 1 do
    begin
      vColumn := TRALDBColumnInfo(vEntry.Columns[vInt]);
      vValue := AInfo.Arg(vColumn.Name);
      if vValue = nil then
        Continue;
      if vWhere <> '' then
        vWhere := vWhere + ' and ';
      vWhere := vWhere + vDialect.Quote(vColumn.Name) + ' = :p' + StringRAL(IntToStr(vInt));
      SetParam(vParams.CreateParam(ftString, 'p' + IntToStr(vInt), ptInput), vValue, vColumn);
    end;
    vSQL := 'select ' + vEntry.SelectList + ' from ' + vDialect.Quote(vEntry.Info.Name);
    if vWhere <> '' then
      vSQL := vSQL + ' where ' + vWhere;
    vOrder := RALTrim(AInfo.ArgAsString('orderBy'));
    if vOrder <> '' then
    begin
      vDir := '';
      vColName := vOrder;
      if Pos(StringRAL(' '), vOrder) > 0 then
      begin
        vColName := Copy(vOrder, 1, Pos(StringRAL(' '), vOrder) - 1);
        vDir := RALTrim(StringRAL(LowerCase(string(Copy(vOrder, Pos(StringRAL(' '), vOrder) + 1, MaxInt)))));
      end;
      // only an exposed column (the order of a hidden one tells about it), only asc or desc
      vColumn := vEntry.Column(vColName);
      if (vColumn = nil) or ((vDir <> '') and (vDir <> 'asc') and (vDir <> 'desc')) then
      begin
        AInfo.Fail('orderBy must be a column of "' + vEntry.Info.Name + '", with asc or desc.');
        Exit;
      end;
      vSQL := vSQL + ' order by ' + vDialect.Quote(vColumn.Name);
      if vDir = 'desc' then
        vSQL := vSQL + ' desc';
    end;
    vLimit := AInfo.ArgAsInteger('limit', FMaxRows);
    if (vLimit <= 0) or (vLimit > FMaxRows) then
      vLimit := FMaxRows;
    vOffset := AInfo.ArgAsInteger('offset', 0);
    if vOffset < 0 then
      vOffset := 0;
    vSQL := vDialect.Page(vSQL, vLimit, vOffset);
    RunQuery(FDBModule, AInfo, vSQL, vParams, False);
  finally
    vParams.Free;
  end;
end;

procedure TRALGraphQLDBBinding.ResolveOne(AInfo: TRALGraphQLResolve);
var
  vEntry, vList: TRALGraphQLDBTable;
  vDialect: TRALDBDialect;
  vParams: TParams;
begin
  vEntry := TRALGraphQLDBTable(AInfo.Data);
  if (FDBModule = nil) or (vEntry = nil) then
  begin
    AInfo.Fail('No table for "' + AInfo.FieldName + '".');
    Exit;
  end;
  if not Allowed(AInfo) then
    Exit;
  vList := vEntry.List;
  vDialect := RALDBDialect(FDBModule.DatabaseType);
  vParams := TParams.Create;
  try
    SetParam(vParams.CreateParam(ftString, 'k', ptInput), AInfo.Arg(vEntry.KeyColumn),
      vList.Column(vEntry.KeyColumn));
    RunQuery(FDBModule, AInfo, 'select ' + vList.SelectList + ' from ' + vDialect.Quote(vList.Info.Name) +
      ' where ' + vDialect.Quote(vEntry.KeyColumn) + ' = :k', vParams, True);
  finally
    vParams.Free;
  end;
end;

end.
