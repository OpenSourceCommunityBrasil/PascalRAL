{ The catalog of tables (columns, keys, defaults, generated values) read from
  the database itself, the same through every driver, and the SQL dialect of
  each database: quoting, paging and case-insensitive matching. }
unit RALDBCatalog;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, DB, Contnrs,
  RALTypes, RALTools, RALDBBase;

type
  /// One column of a table, as the catalog describes it.
  TRALDBColumnInfo = class
  private
    FAutoIncrement: Boolean;
    FDataType: TFieldType;
    FDBType: StringRAL;
    FDefaultValue: StringRAL;
    FKeyOrder: IntegerRAL;
    FName: StringRAL;
    FNullable: Boolean;
    FPrecision: IntegerRAL;
    FScale: IntegerRAL;
    FSize: IntegerRAL;
  public
    /// Whether it is part of the primary key.
    function IsKey: Boolean;

    /// Whether the database fills it (identity, sequence, auto_increment, rowid).
    property AutoIncrement: Boolean read FAutoIncrement write FAutoIncrement;
    /// The field type it maps to.
    property DataType: TFieldType read FDataType write FDataType;
    /// The type as the database names it.
    property DBType: StringRAL read FDBType write FDBType;
    /// The default expression as the database keeps it; empty when none.
    property DefaultValue: StringRAL read FDefaultValue write FDefaultValue;
    /// Its position in the primary key, from 1; 0 when it is not part of it.
    property KeyOrder: IntegerRAL read FKeyOrder write FKeyOrder;
    /// The column name as the catalog spells it.
    property Name: StringRAL read FName write FName;
    /// Whether it accepts null.
    property Nullable: Boolean read FNullable write FNullable;
    /// Total digits of a numeric column; 0 when not numeric.
    property Precision: IntegerRAL read FPrecision write FPrecision;
    /// Digits after the point of a numeric column.
    property Scale: IntegerRAL read FScale write FScale;
    /// Characters of a text column; 0 when unlimited or not text.
    property Size: IntegerRAL read FSize write FSize;
  end;

  /// A table or view and its columns, in the order the table declares them.
  TRALDBTableInfo = class
  private
    /// The columns, owned.
    FColumns: TObjectList;
    FName: StringRAL;
    FSchema: StringRAL;

    function GetColumn(AIndex: IntegerRAL): TRALDBColumnInfo;
  public
    constructor Create;
    destructor Destroy; override;

    /// Adds a column named AName and returns it.
    function AddColumn(const AName: StringRAL): TRALDBColumnInfo;
    /// How many columns it has.
    function ColumnCount: IntegerRAL;
    /// The column named AName, case-insensitive; nil when there is none.
    function FindColumn(const AName: StringRAL): TRALDBColumnInfo;
    /// The primary key columns in key order, separated by commas.
    function KeyFields: StringRAL;

    /// The columns by position.
    property Columns[AIndex: IntegerRAL]: TRALDBColumnInfo read GetColumn; default;
    /// The table name as the catalog spells it.
    property Name: StringRAL read FName write FName;
    /// The schema; empty for the current one.
    property Schema: StringRAL read FSchema write FSchema;
  end;

  { How a database writes what differs between them in the SQL RAL generates:
    identifiers, paging and case-insensitive matching. }
  TRALDBDialect = class
  public
    { For a database without InsertReturning, the select of the columns AKeys
      (quoted, separated by commas) of the row the last insert of the connection
      put into ATable: by its rowid (SQLite), or by AAutoIncrement (the quoted
      auto-increment column, '' for none) and last_insert_id() (MySQL); '' when
      it cannot tell. An insert a trigger makes does not change what it reads. }
    function InsertedKeysSQL(const ATable, AKeys, AAutoIncrement: StringRAL): StringRAL; virtual;
    /// Whether INSERT ... RETURNING answers the columns the database filled.
    function InsertReturning: Boolean; virtual;
    /// A condition that AColumn (already quoted) contains AParam ignoring case.
    function LikeNoCase(const AColumn, AParam: StringRAL): StringRAL; virtual;
    /// The SQL of ASQL (a select) limited to ALimit rows from AOffset; ALimit 0 = all.
    function Page(const ASQL: StringRAL; ALimit, AOffset: Int64RAL): StringRAL; virtual;
    /// AName quoted as an identifier.
    function Quote(const AName: StringRAL): StringRAL; virtual;
  end;

  /// Firebird: ROWS for paging.
  TRALDBDialectFirebird = class(TRALDBDialect)
  public
    function InsertReturning: Boolean; override;
    function Page(const ASQL: StringRAL; ALimit, AOffset: Int64RAL): StringRAL; override;
  end;

  /// MySQL and MariaDB: backtick identifiers.
  TRALDBDialectMySQL = class(TRALDBDialect)
  public
    function InsertedKeysSQL(const ATable, AKeys, AAutoIncrement: StringRAL): StringRAL; override;
    function Quote(const AName: StringRAL): StringRAL; override;
  end;

  /// PostgreSQL: ILIKE.
  TRALDBDialectPostgreSQL = class(TRALDBDialect)
  public
    function InsertReturning: Boolean; override;
    function LikeNoCase(const AColumn, AParam: StringRAL): StringRAL; override;
  end;

/// The dialect of ADatabaseType; shared, never freed by the caller.
function RALDBDialect(ADatabaseType: TRALDatabaseType): TRALDBDialect;
{ The table or view ATable (schema.name allowed) of ADatabase, read from its
  catalog; nil when there is none. The caller frees it. }
function RALDBTableInfo(ADatabase: TRALDBBase; const ATable: StringRAL): TRALDBTableInfo;
/// The field type the database type name ADBType maps to.
function RALDBFieldTypeOf(const ADBType: StringRAL; AScale: IntegerRAL = 0): TFieldType;

implementation

var
  /// The dialects by database type.
  vDialects: array[TRALDatabaseType] of TRALDBDialect;

/// The lowercase of ASCII AText.
function Lower(const AText: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := AText;
  for vInt := 1 to Length(Result) do
    if Result[vInt] in ['A'..'Z'] then
      Result[vInt] := AnsiChar(Ord(Result[vInt]) + 32);
end;

/// Whether ASub is part of AText, ASCII case-insensitive.
function Has(const AText, ASub: StringRAL): Boolean;
begin
  Result := Pos(string(Lower(ASub)), string(Lower(AText))) > 0;
end;

/// The text of the field AName of ADataset; '' when null or missing.
function FieldText(ADataset: TDataSet; const AName: string): StringRAL;
var
  vField: TField;
begin
  vField := ADataset.FindField(AName);
  if (vField = nil) or vField.IsNull then
    Result := ''
  else
    Result := RALTrim(StringRAL({$IFDEF FPC}vField.AsString{$ELSE}UTF8Encode(vField.AsString){$ENDIF}));
end;

/// The integer of the field AName of ADataset; 0 when null or missing.
function FieldInt(ADataset: TDataSet; const AName: string): IntegerRAL;
begin
  Result := StrToIntDef(string(FieldText(ADataset, AName)), 0);
end;

/// A new param list with AName = AValue for each pair.
function NewParams(const ANames: array of string; const AValues: array of StringRAL): TParams;
var
  vInt: IntegerRAL;
  vParam: TParam;
begin
  Result := TParams.Create;
  for vInt := 0 to High(ANames) do
  begin
    vParam := Result.CreateParam(ftString, ANames[vInt], ptInput);
    vParam.AsString := {$IFDEF FPC}AValues[vInt]{$ELSE}UTF8ToString(AValues[vInt]){$ENDIF};
  end;
end;

function RALDBFieldTypeOf(const ADBType: StringRAL; AScale: IntegerRAL): TFieldType;
var
  vType: StringRAL;
begin
  vType := Lower(ADBType);
  if Has(vType, 'bool') or (vType = 'bit') then
    Result := ftBoolean
  else if Has(vType, 'bigint') or Has(vType, 'int8') then
    Result := ftLargeint
  else if Has(vType, 'smallint') or Has(vType, 'tinyint') or Has(vType, 'int2') then
    Result := ftSmallint
  else if Has(vType, 'int') then
    Result := ftInteger
  else if Has(vType, 'numeric') or Has(vType, 'decimal') or Has(vType, 'money') then
    Result := ftBCD
  else if Has(vType, 'double') or Has(vType, 'float') or Has(vType, 'real') then
    Result := ftFloat
  else if Has(vType, 'timestamp') or Has(vType, 'datetime') then
    Result := ftDateTime
  else if Has(vType, 'date') then
    Result := ftDate
  else if Has(vType, 'time') then
    Result := ftTime
  else if Has(vType, 'blob') or Has(vType, 'bytea') or Has(vType, 'binary') then
    Result := ftBlob
  else if Has(vType, 'text') or Has(vType, 'clob') or Has(vType, 'json') then
    Result := ftMemo
  else
    Result := ftString;
end;

/// The Firebird type name of the code AType of rdb$fields, with its subtype and scale.
function FirebirdTypeName(AType, ASubType, AScale: IntegerRAL): StringRAL;
begin
  if (AScale < 0) and (AType in [7, 8, 16]) then
    Result := 'numeric'
  else
    case AType of
      7: Result := 'smallint';
      8: Result := 'integer';
      10: Result := 'float';
      12: Result := 'date';
      13: Result := 'time';
      14: Result := 'char';
      16: Result := 'bigint';
      23: Result := 'boolean';
      27: Result := 'double precision';
      35: Result := 'timestamp';
      37: Result := 'varchar';
      261:
        if ASubType = 1 then
          Result := 'blob text'
        else
          Result := 'blob';
    else
      Result := StringRAL('type ' + IntToStr(AType));
    end;
end;

/// Splits ATable into ASchema and AName at the last dot.
procedure SplitName(const ATable: StringRAL; out ASchema, AName: StringRAL);
var
  vInt: IntegerRAL;
begin
  ASchema := '';
  AName := ATable;
  for vInt := Length(ATable) downto 1 do
    if ATable[vInt] = '.' then
    begin
      ASchema := Copy(ATable, 1, vInt - 1);
      AName := Copy(ATable, vInt + 1, Length(ATable));
      Exit;
    end;
end;

/// Fills AInfo from the SQLite catalog; False when the table does not exist.
function SQLiteInfo(ADatabase: TRALDBBase; AInfo: TRALDBTableInfo): Boolean;
var
  vParams: TParams;
  vQuery: TDataSet;
  vColumn: TRALDBColumnInfo;
  vKeys: IntegerRAL;

  { the size and scale a declared type carries, varchar(60) or numeric(10,2):
    SQLite keeps the declaration as it was written }
  procedure ReadSize(AColumn: TRALDBColumnInfo);
  var
    vOpen, vComma, vClose: IntegerRAL;
    vType: StringRAL;
  begin
    vType := AColumn.DBType;
    vOpen := Pos(StringRAL('('), vType);
    vClose := Pos(StringRAL(')'), vType);
    if (vOpen = 0) or (vClose < vOpen) then
      Exit;
    vType := Copy(vType, vOpen + 1, vClose - vOpen - 1);
    vComma := Pos(StringRAL(','), vType);
    if vComma > 0 then
    begin
      AColumn.Scale := StrToIntDef(Trim(string(Copy(vType, vComma + 1, MaxInt))), 0);
      vType := Copy(vType, 1, vComma - 1);
    end;
    AColumn.Size := StrToIntDef(Trim(string(vType)), 0);
    AColumn.Precision := AColumn.Size;
  end;

begin
  vParams := NewParams(['ptable'], [AInfo.Name]);
  try
    vQuery := ADatabase.OpenCompatible('select name, type, "notnull", dflt_value, pk ' +
      'from pragma_table_info(:ptable) order by cid', vParams);
  finally
    vParams.Free;
  end;
  try
    vKeys := 0;
    while not vQuery.EOF do
    begin
      vColumn := AInfo.AddColumn(FieldText(vQuery, 'name'));
      vColumn.DBType := FieldText(vQuery, 'type');
      ReadSize(vColumn);
      vColumn.Nullable := FieldInt(vQuery, 'notnull') = 0;
      vColumn.DefaultValue := FieldText(vQuery, 'dflt_value');
      vColumn.KeyOrder := FieldInt(vQuery, 'pk');
      if vColumn.KeyOrder > 0 then
        Inc(vKeys);
      vQuery.Next;
    end;
  finally
    vQuery.Free;
  end;
  Result := AInfo.ColumnCount > 0;
  // A lone INTEGER PRIMARY KEY is the rowid: SQLite fills it.
  if (vKeys = 1) then
    for vKeys := 0 to AInfo.ColumnCount - 1 do
      if AInfo[vKeys].IsKey and (Lower(AInfo[vKeys].DBType) = 'integer') then
        AInfo[vKeys].AutoIncrement := True;
end;

/// Fills AInfo from the PostgreSQL catalog; False when the table does not exist.
function PostgresInfo(ADatabase: TRALDBBase; AInfo: TRALDBTableInfo): Boolean;
var
  vParams: TParams;
  vQuery: TDataSet;
  vColumn: TRALDBColumnInfo;
  vOrder: IntegerRAL;
begin
  vParams := NewParams(['pschema', 'pschema2', 'ptable'], [AInfo.Schema, AInfo.Schema, AInfo.Name]);
  try
    vQuery := ADatabase.OpenCompatible('select c.column_name, c.data_type, ' +
      'c.character_maximum_length, c.numeric_precision, c.numeric_scale, c.is_nullable, ' +
      'c.column_default, c.is_identity, ' +
      '(select k.ordinal_position from information_schema.table_constraints t ' +
      'join information_schema.key_column_usage k on k.constraint_name = t.constraint_name ' +
      'and k.table_schema = t.table_schema and k.table_name = t.table_name ' +
      'where t.constraint_type = ''PRIMARY KEY'' and t.table_schema = c.table_schema ' +
      'and t.table_name = c.table_name and k.column_name = c.column_name) as key_order ' +
      'from information_schema.columns c where c.table_name = :ptable and ' +
      '(c.table_schema = :pschema or (:pschema2 = '''' and c.table_schema = current_schema())) ' +
      'order by c.ordinal_position', vParams);
  finally
    vParams.Free;
  end;
  try
    while not vQuery.EOF do
    begin
      vColumn := AInfo.AddColumn(FieldText(vQuery, 'column_name'));
      vColumn.DBType := FieldText(vQuery, 'data_type');
      vColumn.Size := FieldInt(vQuery, 'character_maximum_length');
      vColumn.Precision := FieldInt(vQuery, 'numeric_precision');
      vColumn.Scale := FieldInt(vQuery, 'numeric_scale');
      vColumn.Nullable := Lower(FieldText(vQuery, 'is_nullable')) = 'yes';
      vColumn.DefaultValue := FieldText(vQuery, 'column_default');
      vOrder := FieldInt(vQuery, 'key_order');
      vColumn.KeyOrder := vOrder;
      vColumn.AutoIncrement := (Lower(FieldText(vQuery, 'is_identity')) = 'yes') or
        (Copy(Lower(vColumn.DefaultValue), 1, 8) = 'nextval(');
      vQuery.Next;
    end;
  finally
    vQuery.Free;
  end;
  Result := AInfo.ColumnCount > 0;
end;

/// Fills AInfo from the MySQL catalog; False when the table does not exist.
function MySQLInfo(ADatabase: TRALDBBase; AInfo: TRALDBTableInfo): Boolean;
var
  vParams: TParams;
  vQuery: TDataSet;
  vColumn: TRALDBColumnInfo;
  vKey: IntegerRAL;
begin
  vParams := NewParams(['pschema', 'ptable'], [AInfo.Schema, AInfo.Name]);
  try
    vQuery := ADatabase.OpenCompatible('select column_name, data_type, column_type, ' +
      'character_maximum_length, numeric_precision, numeric_scale, is_nullable, ' +
      'column_default, column_key, extra from information_schema.columns ' +
      'where table_schema = coalesce(nullif(:pschema, ''''), database()) and ' +
      'table_name = :ptable order by ordinal_position', vParams);
  finally
    vParams.Free;
  end;
  try
    vKey := 0;
    while not vQuery.EOF do
    begin
      vColumn := AInfo.AddColumn(FieldText(vQuery, 'column_name'));
      vColumn.DBType := FieldText(vQuery, 'data_type');
      { BOOLEAN of MySQL is TINYINT(1): read as a boolean, as the drivers do, so
        a filter takes true/false for it }
      if Lower(FieldText(vQuery, 'column_type')) = 'tinyint(1)' then
        vColumn.DBType := 'boolean';
      vColumn.Size := FieldInt(vQuery, 'character_maximum_length');
      vColumn.Precision := FieldInt(vQuery, 'numeric_precision');
      vColumn.Scale := FieldInt(vQuery, 'numeric_scale');
      vColumn.Nullable := Lower(FieldText(vQuery, 'is_nullable')) = 'yes';
      vColumn.DefaultValue := FieldText(vQuery, 'column_default');
      if Lower(FieldText(vQuery, 'column_key')) = 'pri' then
      begin
        Inc(vKey);
        vColumn.KeyOrder := vKey;
      end;
      vColumn.AutoIncrement := Has(FieldText(vQuery, 'extra'), 'auto_increment');
      vQuery.Next;
    end;
  finally
    vQuery.Free;
  end;
  Result := AInfo.ColumnCount > 0;
end;

{ Fills AInfo from the Firebird catalog (3.0 and later); False when there is no
  such table. }
function FirebirdInfo(ADatabase: TRALDBBase; AInfo: TRALDBTableInfo): Boolean;
var
  vParams: TParams;
  vQuery: TDataSet;
  vColumn: TRALDBColumnInfo;
  vScale: IntegerRAL;
begin
  vParams := NewParams(['ptable', 'ptable2'], [AInfo.Name, AInfo.Name]);
  try
    // no alias a keyword: CHAR_LENGTH is reserved, and the query did not parse
    vQuery := ADatabase.OpenCompatible('select trim(rf.rdb$relation_name) as relation_name, ' +
      'trim(rf.rdb$field_name) as column_name, ' +
      'f.rdb$field_type as field_type, f.rdb$field_sub_type as field_subtype, ' +
      'f.rdb$character_length as char_count, f.rdb$field_precision as field_precision, ' +
      'f.rdb$field_scale as field_scale, coalesce(rf.rdb$null_flag, f.rdb$null_flag, 0) ' +
      'as not_null, cast(rf.rdb$default_source as varchar(255)) as default_source, ' +
      'rf.rdb$identity_type as identity_type, ' +
      '(select s.rdb$field_position + 1 from rdb$relation_constraints c ' +
      'join rdb$index_segments s on s.rdb$index_name = c.rdb$index_name ' +
      'where c.rdb$constraint_type = ''PRIMARY KEY'' and c.rdb$relation_name = ' +
      'upper(:ptable2) and s.rdb$field_name = rf.rdb$field_name) as key_order ' +
      'from rdb$relation_fields rf join rdb$fields f on f.rdb$field_name = ' +
      'rf.rdb$field_source where rf.rdb$relation_name = upper(:ptable) ' +
      'order by rf.rdb$field_position', vParams);
  finally
    vParams.Free;
  end;
  try
    { the names as the catalog spells them: the dialect quotes them, and a quoted
      name is case sensitive in Firebird ("id" is not the column ID) }
    if not vQuery.EOF then
      AInfo.Name := FieldText(vQuery, 'RELATION_NAME');
    while not vQuery.EOF do
    begin
      vColumn := AInfo.AddColumn(FieldText(vQuery, 'COLUMN_NAME'));
      vScale := FieldInt(vQuery, 'FIELD_SCALE');
      vColumn.DBType := FirebirdTypeName(FieldInt(vQuery, 'FIELD_TYPE'),
        FieldInt(vQuery, 'FIELD_SUBTYPE'), vScale);
      vColumn.Size := FieldInt(vQuery, 'CHAR_COUNT');
      vColumn.Precision := FieldInt(vQuery, 'FIELD_PRECISION');
      vColumn.Scale := -vScale;
      vColumn.Nullable := FieldInt(vQuery, 'NOT_NULL') = 0;
      { rdb$default_source keeps the clause as written ("default 1"); the other
        catalogs give only the value }
      vColumn.DefaultValue := StringRAL(Trim(string(FieldText(vQuery, 'DEFAULT_SOURCE'))));
      if SameText(Copy(string(vColumn.DefaultValue), 1, 8), 'default ') then
        vColumn.DefaultValue := StringRAL(Trim(Copy(string(vColumn.DefaultValue), 9, MaxInt)));
      vColumn.KeyOrder := FieldInt(vQuery, 'KEY_ORDER');
      vColumn.AutoIncrement := FieldText(vQuery, 'IDENTITY_TYPE') <> '';
      vQuery.Next;
    end;
  finally
    vQuery.Free;
  end;
  Result := AInfo.ColumnCount > 0;
end;

function RALDBDialect(ADatabaseType: TRALDatabaseType): TRALDBDialect;
begin
  Result := vDialects[ADatabaseType];
end;

function RALDBTableInfo(ADatabase: TRALDBBase; const ATable: StringRAL): TRALDBTableInfo;
var
  vSchema, vName: StringRAL;
  vFound: Boolean;
  vInt: IntegerRAL;
begin
  SplitName(ATable, vSchema, vName);
  Result := TRALDBTableInfo.Create;
  try
    Result.Name := vName;
    Result.Schema := vSchema;
    case ADatabase.DatabaseType of
      dtSQLite: vFound := SQLiteInfo(ADatabase, Result);
      dtPostgreSQL: vFound := PostgresInfo(ADatabase, Result);
      dtMySQL: vFound := MySQLInfo(ADatabase, Result);
    else
      vFound := FirebirdInfo(ADatabase, Result);
    end;
    if not vFound then
      FreeAndNil(Result)
    else
      for vInt := 0 to Result.ColumnCount - 1 do
        Result[vInt].DataType := RALDBFieldTypeOf(Result[vInt].DBType, Result[vInt].Scale);
  except
    Result.Free;
    raise;
  end;
end;

{ TRALDBColumnInfo }

function TRALDBColumnInfo.IsKey: Boolean;
begin
  Result := FKeyOrder > 0;
end;

{ TRALDBTableInfo }

constructor TRALDBTableInfo.Create;
begin
  inherited Create;
  FColumns := TObjectList.Create(True);
end;

destructor TRALDBTableInfo.Destroy;
begin
  FColumns.Free;
  inherited Destroy;
end;

function TRALDBTableInfo.AddColumn(const AName: StringRAL): TRALDBColumnInfo;
begin
  Result := TRALDBColumnInfo.Create;
  Result.Name := AName;
  Result.Nullable := True;
  FColumns.Add(Result);
end;

function TRALDBTableInfo.ColumnCount: IntegerRAL;
begin
  Result := FColumns.Count;
end;

function TRALDBTableInfo.FindColumn(const AName: StringRAL): TRALDBColumnInfo;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FColumns.Count - 1 do
    if RALSameName(Columns[vInt].Name, AName) then
    begin
      Result := Columns[vInt];
      Exit;
    end;
  Result := nil;
end;

function TRALDBTableInfo.GetColumn(AIndex: IntegerRAL): TRALDBColumnInfo;
begin
  Result := TRALDBColumnInfo(FColumns[AIndex]);
end;

function TRALDBTableInfo.KeyFields: StringRAL;
var
  vOrder, vInt: IntegerRAL;
  vFound: Boolean;
begin
  Result := '';
  vOrder := 1;
  repeat
    vFound := False;
    for vInt := 0 to FColumns.Count - 1 do
      if Columns[vInt].KeyOrder = vOrder then
      begin
        if Result <> '' then
          Result := Result + ',';
        Result := Result + Columns[vInt].Name;
        vFound := True;
      end;
    Inc(vOrder);
  until not vFound;
end;

{ TRALDBDialect }

function TRALDBDialect.InsertedKeysSQL(const ATable, AKeys, AAutoIncrement: StringRAL): StringRAL;
begin
  // the rowid of the row, whatever its key is: exact for every table that has one
  Result := 'select ' + AKeys + ' from ' + ATable + ' where rowid = last_insert_rowid()';
end;

function TRALDBDialect.InsertReturning: Boolean;
begin
  // SQLite has it only from 3.35, and the library an application ships may be older
  Result := False;
end;

function TRALDBDialect.LikeNoCase(const AColumn, AParam: StringRAL): StringRAL;
begin
  Result := 'upper(' + AColumn + ') like upper(' + AParam + ')';
end;

function TRALDBDialect.Page(const ASQL: StringRAL; ALimit, AOffset: Int64RAL): StringRAL;
begin
  Result := ASQL;
  if ALimit > 0 then
    Result := Result + ' limit ' + StringRAL(IntToStr(ALimit));
  if AOffset > 0 then
  begin
    if ALimit <= 0 then
      Result := Result + ' limit -1';
    Result := Result + ' offset ' + StringRAL(IntToStr(AOffset));
  end;
end;

function TRALDBDialect.Quote(const AName: StringRAL): StringRAL;
begin
  Result := '"' + StringRAL(StringReplace(string(AName), '"', '""', [rfReplaceAll])) + '"';
end;

{ TRALDBDialectFirebird }

function TRALDBDialectFirebird.Page(const ASQL: StringRAL; ALimit, AOffset: Int64RAL): StringRAL;
begin
  Result := ASQL;
  if ALimit > 0 then
    Result := Result + ' rows ' + StringRAL(IntToStr(AOffset + 1)) + ' to ' +
      StringRAL(IntToStr(AOffset + ALimit))
  else if AOffset > 0 then
    Result := Result + ' rows ' + StringRAL(IntToStr(AOffset + 1)) + ' to 9223372036854775807';
end;

function TRALDBDialectFirebird.InsertReturning: Boolean;
begin
  Result := True;
end;

{ TRALDBDialectMySQL }

function TRALDBDialectMySQL.InsertedKeysSQL(const ATable, AKeys, AAutoIncrement: StringRAL): StringRAL;
begin
  { MariaDB has RETURNING and MySQL has not, and both are dtMySQL: the one
    auto-increment column a table may have finds the row }
  if AAutoIncrement = '' then
    Result := ''
  else
    Result := 'select ' + AKeys + ' from ' + ATable + ' where ' + AAutoIncrement +
      ' = last_insert_id()';
end;

function TRALDBDialectMySQL.Quote(const AName: StringRAL): StringRAL;
begin
  Result := '`' + StringRAL(StringReplace(string(AName), '`', '``', [rfReplaceAll])) + '`';
end;

{ TRALDBDialectPostgreSQL }

function TRALDBDialectPostgreSQL.InsertReturning: Boolean;
begin
  // lastval() answers the last sequence of the session, which may be a trigger's
  Result := True;
end;

function TRALDBDialectPostgreSQL.LikeNoCase(const AColumn, AParam: StringRAL): StringRAL;
begin
  Result := AColumn + ' ilike ' + AParam;
end;

initialization
  vDialects[dtFirebird] := TRALDBDialectFirebird.Create;
  vDialects[dtSQLite] := TRALDBDialect.Create;
  vDialects[dtMySQL] := TRALDBDialectMySQL.Create;
  vDialects[dtPostgreSQL] := TRALDBDialectPostgreSQL.Create;

finalization
  vDialects[dtFirebird].Free;
  vDialects[dtSQLite].Free;
  vDialects[dtMySQL].Free;
  vDialects[dtPostgreSQL].Free;

end.
