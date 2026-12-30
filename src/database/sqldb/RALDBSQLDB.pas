/// The DBWare driver over sqldb (FPC).
unit RALDBSQLDB;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB,
  SQLDB, SQLDBLib, PQConnection, SQLite3Conn, IBConnection, mysql57conn,
  {$IF FPC_FULLVERSION >= 30200}mysql80conn,{$IFEND} BufDataset,
  XMLDatapacketReader, ibase60dyn, sqlite3dyn, postgres3dyn, FmtBCD, SyncObjs,
  RALDBBase, RALTypes, RALMIMETypes;

type

  /// The DBWare driver over sqldb (FPC).
  TRALDBSQLDB = class(TRALDBBase)
  private
    /// The sqldb connection.
    FConnector: TSQLConnector;
    /// A transaction StartTransaction opened, which only Commit or Rollback end
    FExplicit: boolean;
    /// Loads the client library from LibLocation.
    FLibLocator: TSQLDBLibraryLoader;
    /// The transaction of the connection.
    FTransaction: TSQLTransaction;
  protected
    procedure Conectar; override;
    /// The sqldb connector type of DatabaseType.
    function FindProtocol: StringRAL;
    function NewMemDataset(AParams: TParams): TDataSet; override;
    /// Fires OnAfterConnect with the request.
    procedure OnConnAfterConnect(ASender : TObject);
    /// Fires OnBeforeConnect with the request.
    procedure OnConnBeforeConnect(ASender : TObject);
  public
    constructor Create; override;
    destructor Destroy; override;

    function CanExportNative: boolean; override;
    procedure Commit; override;
    class function DatabaseName: StringRAL; override;
    procedure Disconnect; override;
    procedure ExecSQL(ASQL: StringRAL; AParams: TParams; var ARowsAffected: Int64RAL;
                      var ALastInsertId: Int64RAL); override;
    /// NativeConnection's getter - connects first, see GetNativeConnection
    function GetConnector: TSQLConnector;
    function GetDriverType: TRALDBDriverType; override;
    function GetFieldTable(ADataset: TDataSet; AFieldIndex: IntegerRAL): StringRAL; override;
    function GetNativeConnection: TComponent; override;
    function InTransaction: boolean; override;
    function IsConnected: boolean; override;
    { A TSQLQuery that commits each ExecSQL by itself (sqoAutoCommit), as FireDAC
      and Zeos do }
    function NewNativeQuery: TDataSet; override;
    function OpenCompatible(ASQL: StringRAL; AParams: TParams): TDataset; override;
    function OpenNative(ASQL: StringRAL; AParams: TParams): TDataset; override;
    /// PostgreSQL: the call through libpq in text (sqldb misreads its row).
    function OpenProcCall(ASQL: StringRAL; AParams: TParams): TDataset; override;
    class function PackageDependency: StringRAL; override;
    procedure ResetSession; override;
    procedure Rollback; override;
    procedure SaveToStream(ADataset: TDataSet; AStream: TStream;
                             var AContentType: StringRAL;
                             var ANative: boolean); override;
    procedure StartTransaction; override;

    /// The TSQLConnector this driver opens - see GetNativeConnection
    property NativeConnection: TSQLConnector read GetConnector;
  end;

implementation

{ TBufDataset leaves LoadBlobIntoBuffer abstract - only the packets of a query
  reach it, not a dataset in memory - and FPC warns at every Create }
{$WARN 4046 OFF}{$WARN 5062 OFF}

{ the connection of a sqldb transaction: TPQTransactionHandle from FPC 3.2.3 on,
  the protected field of TPQTrans in 3.2.2 }
{$IF DECLARED(TPQTransactionHandle)}
  {$DEFINE RALPQTEXTCALL}
{$ELSEIF DECLARED(TPQTrans)}
  {$DEFINE RALPQTEXTCALL}
  {$DEFINE RALPQTRANSFIELD}
type
  TRALPQTransAccess = class(TPQTrans);
{$IFEND}

var
  { one reference to the Firebird client library, kept for the life of the
    process. sqldb loads fbclient on the first connection and, when its own
    counter drops back to zero, calls fb_shutdown() before unloading it
    (ibase60.inc, ReleaseIBase60). fb_shutdown is final for that DLL image:
    every later attach through it answers "connection shutdown" (GDS
    335544856). With the pool off a driver lives one request, so the counter
    hits zero after every request - harmless while sqldb is the only user,
    because the DLL really unloads and the next request loads a fresh one,
    but fatal as soon as anything else in the process holds the same image
    (Zeos, or an application connection): the image stays loaded, shut down
    for everybody. Holding a reference here keeps the counter above zero,
    so fb_shutdown never runs while the process lives. }
  gFirebirdPinned: Boolean = False;
  { Opening a connection loads and reference-counts the client library
    (sqlite3dyn, ibase60dyn, the SQLDBLib loader), and none of that counting
    is thread-safe: requests connecting at once, each with its own driver,
    crash. One open at a time costs nothing next to the request itself }
  gOpenLock: TCriticalSection;

{ TRALDBSQLDB }

procedure TRALDBSQLDB.Conectar;
begin
  if FConnector.Connected then
    Exit;

  FConnector.DatabaseName  := Database;
  FConnector.HostName      := Hostname;
  FConnector.UserName      := Username;
  FConnector.Password      := Password;
  { each connector reads its own name: PQConnection passes every param to
    libpq as it is, and libpq knows only 'port'; MySQL and Firebird read 'Port' }
  if Port <> 0 then
    if DatabaseType = dtPostgreSQL then
      FConnector.Params.Values['port'] := IntToStr(Port)
    else
      FConnector.Params.Values['Port'] := IntToStr(Port);
  FConnector.ConnectorType := FindProtocol;
  FConnector.LoginPrompt   := False;

  // same reason as the FireDAC driver: without a charset Firebird rejects
  // accented text. empty means "let us choose", not "leave it unset".
  if CharacterSet <> '' then
    FConnector.CharSet := CharacterSet
  else if DatabaseType = dtFirebird then
    FConnector.CharSet := 'UTF8';
  FLibLocator.ConnectionType := FindProtocol;
  FLibLocator.LibraryName := LibLocation;

  ApplyConnectionParams(FConnector.Params);

  FConnector.BeforeConnect := @OnConnBeforeConnect;
  FConnector.AfterConnect := @OnConnAfterConnect;

  gOpenLock.Enter;
  try
    try
      // only take over library loading when LibLocation was actually given.
      // enabling the loader with an empty LibraryName makes sqldb try to load ""
      // and fail - and an empty LibLocation is the default, i.e. every bit of
      // code that already existed. without it sqldb finds the library as usual.
      FLibLocator.Enabled := LibLocation <> '';
      FConnector.Open;
      { SQLite refuses a second connection touching a busy file with "database
        is locked" at once, and sqldb has no property to make it wait. FireDAC
        waits up to 10 s by default; the same is set on the handle right after
        the open, so a pooled SQLite behaves alike under every driver }
      if (DatabaseType = dtSQLite) and Assigned(sqlite3_busy_timeout) and
         (FConnector.Handle <> nil) then
        sqlite3_busy_timeout(FConnector.Handle, 10000);
      { right after a successful open the library is loaded and counted, so the
        parameterless InitialiseIBase60 only increments - no second load, no
        name conflict with whatever LibLocation pointed at }
      if (DatabaseType = dtFirebird) and not gFirebirdPinned then
      begin
        InitialiseIBase60;
        gFirebirdPinned := True;
      end;
    except
      on e: Exception do
      begin
        if Assigned(OnErrorConnect) then
          OnErrorConnect(FConnector, e.Message, Request);
        raise;
      end;
    end;
  finally
    gOpenLock.Leave;
  end;
end;

function TRALDBSQLDB.FindProtocol: StringRAL;
begin
  case DatabaseType of
    dtFirebird   : Result := 'Firebird';
    dtSQLite     : Result := 'SQLite3';
    { the sqldb connector must match the client library (TMySQL51Connection
      refuses libmysql 8.0: "can not work with the installed MySQL client
      version"); MySQL 8 is the one supported today }
    dtMySQL      : Result := {$IF FPC_FULLVERSION >= 30200}'MySQL 8.0'{$ELSE}'MySQL 5.7'{$IFEND};
    dtPostgreSQL : Result := 'PostgreSQL';
  end;
end;

function TRALDBSQLDB.NewMemDataset(AParams: TParams): TDataSet;
begin
  Result := TBufDataset.Create(nil);
  try
    AddOutputDefs(AParams, Result.FieldDefs);
    // CreateDataset opens it
    TBufDataset(Result).CreateDataset;
  except
    FreeAndNil(Result);
    raise;
  end;
end;

procedure TRALDBSQLDB.OnConnBeforeConnect(ASender: TObject);
begin
  if Assigned(OnBeforeConnect) then
    OnBeforeConnect(ASender, Request);
end;

procedure TRALDBSQLDB.OnConnAfterConnect(ASender: TObject);
begin
  if Assigned(OnAfterConnect) then
    OnAfterConnect(ASender, Request);
end;

function TRALDBSQLDB.GetDriverType: TRALDBDriverType;
begin
  Result := qtLazSQL;
end;

function TRALDBSQLDB.GetFieldTable(ADataset: TDataSet; AFieldIndex: IntegerRAL): StringRAL;
var
  vInfo: TSQLStatementInfo;
begin
  vInfo := FConnector.GetStatementInfo(TSQLQuery(ADataset).SQL.Text);
  Result := vInfo.TableName;
end;

constructor TRALDBSQLDB.Create;
begin
  FConnector := TSQLConnector.Create(nil);
  FLibLocator := TSQLDBLibraryLoader.Create(nil);

  FTransaction := TSQLTransaction.Create(nil);
  FTransaction.DataBase := FConnector;
  FTransaction.Action := caCommitRetaining;
end;

destructor TRALDBSQLDB.Destroy;
begin
  FreeAndNil(FTransaction);
  { closing releases the library reference - the same unprotected counting
    that Conectar serialises, so it takes the same lock }
  if gOpenLock <> nil then
    gOpenLock.Enter;
  try
    FreeAndNil(FConnector);
    FreeAndNil(FLibLocator);
  finally
    if gOpenLock <> nil then
      gOpenLock.Leave;
  end;
  inherited Destroy;
end;

procedure TRALDBSQLDB.Disconnect;
begin
  ResetSession;
  if FConnector.Connected then
  begin
    gOpenLock.Enter;
    try
      FConnector.Close;
    finally
      gOpenLock.Leave;
    end;
  end;
end;

{ Connected - and with it configured - on the way out: Database, credentials
  and the driver settings are only applied by Conectar, and with the pool off
  (the default) nothing had called it yet, so a route that took this
  connection got one that knew no database. Conectar returns at once when
  the connection is already open. }
function TRALDBSQLDB.GetNativeConnection: TComponent;
begin
  Result := GetConnector;
end;

function TRALDBSQLDB.GetConnector: TSQLConnector;
begin
  Conectar;
  Result := FConnector;
end;

function TRALDBSQLDB.IsConnected : boolean;
begin
  Result := FConnector.Connected;
end;

procedure TRALDBSQLDB.StartTransaction;
begin
  Conectar;
  { what the statements before left retained is committed already
    (CommitRetaining); closing it lets the next one start clean }
  if FTransaction.Active then
    FTransaction.Commit;
  FTransaction.StartTransaction;
  FExplicit := True;
end;

procedure TRALDBSQLDB.Commit;
begin
  if FExplicit then
  begin
    FExplicit := False;
    FTransaction.Commit;
  end
  else if FTransaction.Active then
    FTransaction.CommitRetaining;
end;

procedure TRALDBSQLDB.Rollback;
begin
  if FExplicit then
  begin
    FExplicit := False;
    FTransaction.Rollback;
  end
  else if FTransaction.Active then
    FTransaction.RollbackRetaining;
end;

function TRALDBSQLDB.InTransaction: boolean;
begin
  Result := FExplicit;
end;

function TRALDBSQLDB.NewNativeQuery: TDataSet;
begin
  Conectar;
  Result := TSQLQuery.Create(nil);
  TSQLQuery(Result).DataBase := FConnector;
  TSQLQuery(Result).Options := TSQLQuery(Result).Options + [sqoAutoCommit];
end;

procedure TRALDBSQLDB.ResetSession;
begin
  { a transaction StartTransaction opened and nobody closed is undone, as on
    the other drivers }
  if FExplicit then
  begin
    FExplicit := False;
    if FTransaction.Active then
      FTransaction.Rollback;
    Exit;
  end;
  { unlike Zeos and FireDAC there is an explicit transaction here. ExecSQL
    commits its own statements now; what closing it (Action, caCommitRetaining)
    still persists is whatever a route wrote through GetNativeConnection, which
    is what destroying the driver did at the end of every request. Rolling back
    instead would silently throw that away once pooling is on.
    SQLDB reopens the transaction by itself on the next query }
  if FTransaction.Active then
    FTransaction.Active := False;
end;

function TRALDBSQLDB.OpenNative(ASQL : StringRAL; AParams : TParams) : TDataset;
var
  vQuery: TSQLQuery;
begin
  Result := nil;

  Conectar;

  vQuery := TSQLQuery.Create(nil);
  try
    // the native answer is TBufDataset.SaveToStream, which needs the rows buffered
    vQuery.UniDirectional := False;
    vQuery.DataBase := FConnector;
    { without params to bind, a :name is text of the statement (a Firebird PSQL
      body: "into :id"); sqldb would turn it into a ? and the server refuses it }
    vQuery.ParamCheck := (AParams <> nil) and (AParams.Count > 0);
    vQuery.Close;
    vQuery.SQL.Text := ASQL;
    BindParams(AParams, vQuery.Params);
    vQuery.Open;

    Result := vQuery;
  except
    on e: Exception do
    begin
      if Assigned(OnErrorQuery) then
        OnErrorQuery(vQuery, e.Message, Request);
      { nobody else holds it yet, and the pool keeps the connection
        alive }
      vQuery.Free;
      raise;
    end;
  end;
end;

function TRALDBSQLDB.OpenProcCall(ASQL: StringRAL; AParams: TParams): TDataset;
{$IFDEF RALPQTEXTCALL}
var
  vConn: PPGconn;
  vRes: PPGresult;
  vSQL: AnsiString;
  vText: array of AnsiString;
  vValues: array of PAnsiChar;
  vInt, vCol, vSize: IntegerRAL;
  vParam: TParam;
  vFormat: TFormatSettings;
  vSet: TBufDataset;
{$ENDIF}
begin
  {$IFDEF RALPQTEXTCALL}
  if DatabaseType <> dtPostgreSQL then
    Exit(inherited OpenProcCall(ASQL, AParams));

  { PostgreSQL answers the row of a CALL in text whatever format was asked, and
    sqldb reads every row as binary: an integer 42 arrived as 875692032 (FPC 3.3
    refuses it instead). The call goes through libpq asking text, on the
    connection of the transaction, and the outputs come back as text fields,
    which RowToOutputs gives to params of the catalog's types. }
  Conectar;
  if not FTransaction.Active then
    FTransaction.StartTransaction;
  {$IFDEF RALPQTRANSFIELD}
  vConn := TRALPQTransAccess(FTransaction.Handle).PGConn;
  {$ELSE}
  vConn := TPQTransactionHandle(FTransaction.Handle).Handle.NativeConn;
  {$ENDIF}

  vFormat := DefaultFormatSettings;
  vFormat.DecimalSeparator := '.';
  vFormat.ThousandSeparator := #0;
  vSQL := AnsiString(ASQL);
  SetLength(vText, AParams.Count);
  SetLength(vValues, AParams.Count);
  // from the last: :ralp1 would also match the start of :ralp10
  for vInt := Pred(AParams.Count) downto 0 do
  begin
    vParam := AParams.Items[vInt];
    vSQL := StringReplace(vSQL, ':' + vParam.Name, '$' + IntToStr(vInt + 1), [rfReplaceAll]);
    if vParam.IsNull then
    begin
      vValues[vInt] := nil;
      Continue;
    end;
    case vParam.DataType of
      ftBoolean:
        if vParam.AsBoolean then
          vText[vInt] := 'true'
        else
          vText[vInt] := 'false';
      ftDate:
        vText[vInt] := FormatDateTime('yyyy"-"mm"-"dd', vParam.AsDateTime);
      ftTime:
        vText[vInt] := FormatDateTime('hh":"nn":"ss.zzz', vParam.AsDateTime, vFormat);
      ftDateTime, ftTimeStamp:
        vText[vInt] := FormatDateTime('yyyy"-"mm"-"dd hh":"nn":"ss.zzz', vParam.AsDateTime, vFormat);
      ftFloat, ftCurrency:
        vText[vInt] := FloatToStr(vParam.AsFloat, vFormat);
      ftBCD, ftFMTBcd:
        vText[vInt] := BCDToStr(vParam.AsFMTBCD, vFormat);
    else
      vText[vInt] := AnsiString(vParam.AsString);
    end;
    vValues[vInt] := PAnsiChar(vText[vInt]);
  end;

  if Length(vValues) > 0 then
    vRes := PQexecParams(vConn, PAnsiChar(vSQL), Length(vValues), nil, @vValues[0], nil, nil, 0)
  else
    vRes := PQexecParams(vConn, PAnsiChar(vSQL), 0, nil, nil, nil, nil, 0);
  try
    if not (PQresultStatus(vRes) in [PGRES_TUPLES_OK, PGRES_COMMAND_OK]) then
      DatabaseError(string(PQresultErrorMessage(vRes)));
    vSet := TBufDataset.Create(nil);
    try
      for vCol := 0 to Pred(PQnfields(vRes)) do
      begin
        vSize := 1;
        if (PQntuples(vRes) > 0) and (PQgetlength(vRes, 0, vCol) > vSize) then
          vSize := PQgetlength(vRes, 0, vCol);
        vSet.FieldDefs.Add(string(PQfname(vRes, vCol)), ftString, vSize);
      end;
      vSet.CreateDataset;
      if PQntuples(vRes) > 0 then
      begin
        vSet.Append;
        for vCol := 0 to Pred(PQnfields(vRes)) do
          if PQgetisnull(vRes, 0, vCol) = 0 then
            vSet.Fields[vCol].AsString := string(PQgetvalue(vRes, 0, vCol));
        vSet.Post;
        vSet.First;
      end;
      Result := vSet;
    except
      vSet.Free;
      raise;
    end;
  finally
    PQclear(vRes);
  end;
  {$ELSE}
  Result := inherited OpenProcCall(ASQL, AParams);
  {$ENDIF}
end;

procedure TRALDBSQLDB.SaveToStream(ADataset: TDataSet; AStream: TStream;
  var AContentType: StringRAL; var ANative: boolean);
begin
  { XMLDatapacketReader, in the uses, registers dfXML, the one XML format fcl-db
    reads; its text goes through the system code page, which is UTF-8 under RAL }
  if Pos(StringRAL('xml'), AContentType) > 0 then
  begin
    TSQLQuery(ADataset).SaveToStream(AStream, dfXML);
    AContentType := rctAPPLICATIONXML;
  end
  else
  begin
    TSQLQuery(ADataset).SaveToStream(AStream, dfBinary);
    AContentType := rctAPPLICATIONOCTETSTREAM;
  end;
end;

function TRALDBSQLDB.CanExportNative: boolean;
begin
  Result := True;
end;

class function TRALDBSQLDB.DatabaseName: StringRAL;
begin
  Result := 'SQLDB';
end;

class function TRALDBSQLDB.PackageDependency: StringRAL;
begin
  Result := 'raldbsqldbpackage';
end;

function TRALDBSQLDB.OpenCompatible(ASQL: StringRAL; AParams: TParams): TDataset;
var
  vQuery: TSQLQuery;
begin
  Result := nil;

  Conectar;

  vQuery := TSQLQuery.Create(nil);
  try
    vQuery.UniDirectional := True;
    vQuery.DataBase := FConnector;
    { without params to bind, a :name is text of the statement (a Firebird PSQL
      body: "into :id"); sqldb would turn it into a ? and the server refuses it }
    vQuery.ParamCheck := (AParams <> nil) and (AParams.Count > 0);
    vQuery.Close;
    vQuery.SQL.Text := ASQL;
    BindParams(AParams, vQuery.Params);
    vQuery.Open;

    Result := vQuery;
  except
    on e: Exception do
    begin
      if Assigned(OnErrorQuery) then
        OnErrorQuery(vQuery, e.Message, Request);
      { nobody else holds it yet, and the pool keeps the connection
        alive }
      vQuery.Free;
      raise;
    end;
  end;
end;

procedure TRALDBSQLDB.ExecSQL(ASQL: StringRAL; AParams: TParams; var ARowsAffected: Int64RAL;
                              var ALastInsertId: Int64RAL);
var
  vQuery: TSQLQuery;
begin
  Conectar;

  ALastInsertId := 0;
  ARowsAffected := 0;

  vQuery := TSQLQuery.Create(nil);
  try
    try
      vQuery.DataBase := FConnector;
      { without params to bind, a :name is text of the statement (a Firebird PSQL
        body: "into :id"); sqldb would turn it into a ? and the server refuses it }
      vQuery.ParamCheck := (AParams <> nil) and (AParams.Count > 0);
      vQuery.Close;
      vQuery.SQL.Text := ASQL;
      BindParams(AParams, vQuery.Params);
      vQuery.ExecSQL;

      ARowsAffected := vQuery.RowsAffected;
      ReadOutputParams(vQuery.Params, AParams);

      { persisted here, statement by statement, as FireDAC and Zeos do with
        AutoCommit: a commit that fails (a deferred constraint, a
        serialization conflict) must reach the answer }
      if not FExplicit then
        FTransaction.CommitRetaining;

      // one more trip to the server, so only after what can set the id
      if (DatabaseType = dtMySQL) and RALDBMaySetLastId(ASQL) then
      begin
        vQuery.Close;
        vQuery.SQL.Text := 'select last_insert_id()';
        try
          vQuery.Open;

          ALastInsertId := vQuery.Fields[0].AsLargeInt;
        except

        end;
      end;
    except
      on e: Exception do
      begin
        { the statement or its commit failed: nothing of it may stay pending
          for the next statement - PostgreSQL refuses everything after a
          failure until the transaction ends, and a later commit there rolled
          back the statements that had worked. A rollback that fails too means
          a dead connection, which the pool's test drops; the error the caller
          needs is this one }
        if not FExplicit then
          try
            FTransaction.RollbackRetaining;
          except
          end;
        if Assigned(OnErrorQuery) then
          OnErrorQuery(vQuery, e.Message, Request);
        raise;
      end;
    end;
  finally
    FreeAndNil(vQuery);
  end;
end;

initialization
  gOpenLock := TCriticalSection.Create;
  RegisterClass(TRALDBSQLDB);
  RegisterDatabase(TRALDBSQLDB);

finalization
  UnregisterDatabase(TRALDBSQLDB);
  if gFirebirdPinned then
    ReleaseIBase60;
  FreeAndNil(gOpenLock);

end.

