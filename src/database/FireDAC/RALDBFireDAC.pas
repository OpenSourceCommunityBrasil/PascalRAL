/// Base unit for FireDAC wrappings
unit RALDBFireDAC;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, DB,
  {$IFDEF DELPHIXE4UP}
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Comp.UI, FireDAC.Phys,
  FireDAC.Phys.FB, FireDAC.Phys.SQLite, FireDAC.Phys.MySQL,
  FireDAC.Phys.PG, FireDAC.Dapt, FireDAC.Stan.Intf, FireDAC.Stan.StorageJSON,
  FireDAC.Stan.StorageBin, FireDAC.Stan.StorageXML, FireDAC.Stan.Def, FireDAC.Stan.Async,
  FireDAC.Stan.Option, FireDAC.Stan.Param,
  {$ELSE}
  uADCompClient, uADCompDataSet, uADCompGUIx,
  uADPhysIntf,
  uADDAptIntf, uADStanIntf, uADStanStorage, uADStanStorageXML,
  uADStanConst, uADStanUtil, uADStanParam,
  {$ENDIF}
  RALDBBase, RALTypes, RALMIMETypes;

type

  /// The DBWare driver over FireDAC (AnyDAC before XE4).
  TRALDBFireDAC = class(TRALDBBase)
  private
    /// The FireDAC connection.
    FConnector: {$IFDEF DELPHIXE4UP}TFDConnection{$ELSE}TADConnection{$ENDIF};
    /// The driver link, created once per driver.
    {$IFDEF DELPHIXE4UP}FPhysLink: TFDPhysDriverLink;{$ENDIF}
  protected
    procedure Conectar; override;
    /// The FireDAC DriverID of DatabaseType.
    function FindProtocol: StringRAL;
    function NewMemDataset(AParams: TParams): TDataSet; override;
    /// A query on this connection with ASQL and AParams in place - see there
    function NewQuery(const ASQL: StringRAL; AParams: TParams):
      {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
    /// Copies the output params of AQuery back to AParams
    procedure ReadOutputs(AQuery: {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
      AParams: TParams);
    /// Fires OnAfterConnect with the request.
    procedure OnConnAfterConnect(ASender: TObject);
    /// Fires OnBeforeConnect with the request.
    procedure OnConnBeforeConnect(ASender: TObject);
    /// AnyDAC (XE2..XE4) hands the initiator as an interface, FireDAC as an object
    procedure OnConnError(ASender: TObject;
      {$IFDEF DELPHIXE4UP}AInitiator: TObject{$ELSE}const AInitiator: IADStanObject{$ENDIF};
      var AException: Exception);
    /// Fires OnErrorQuery with the message of the error.
    procedure OnQueryError(ASender: TObject;
      {$IFDEF DELPHIXE4UP}AInitiator: TObject{$ELSE}const AInitiator: IADStanObject{$ENDIF};
      var AException: Exception);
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
    function GetConnector: {$IFDEF DELPHIXE4UP}TFDConnection{$ELSE}TADConnection{$ENDIF};
    function GetDriverType: TRALDBDriverType; override;
    function GetFieldTable(ADataset: TDataSet; AFieldIndex: IntegerRAL): StringRAL; override;
    function GetNativeConnection: TComponent; override;
    function InTransaction: boolean; override;
    function IsConnected: boolean; override;
    function NewNativeQuery: TDataSet; override;
    function NextResultSet(ADataset: TDataSet): boolean; override;
    function OpenCompatible(ASQL: StringRAL; AParams: TParams): TDataset; override;
    function OpenNative(ASQL: StringRAL; AParams: TParams): TDataset; override;
    function OpenOrExecSQL(ASQL: StringRAL; AParams: TParams;
      var ARowsAffected: Int64RAL): TDataset; override;
    class function PackageDependency: StringRAL; override;
    procedure ResetSession; override;
    procedure Rollback; override;
    procedure SaveToStream(ADataset: TDataset; AStream: TStream;
                           var AContentType: StringRAL;
                           var ANative: boolean); override;
    procedure StartTransaction; override;

    /// The FireDAC connection this driver opens - see GetNativeConnection
    property NativeConnection: {$IFDEF DELPHIXE4UP}TFDConnection{$ELSE}TADConnection{$ENDIF}
      read GetConnector;
  end;

implementation

{$IFDEF MSWINDOWS}
uses
  {$IFDEF DELPHIXE2UP}Winapi.ActiveX{$ELSE}ActiveX{$ENDIF};
{$ENDIF}

{$IFDEF MSWINDOWS}
{ FireDAC reads and writes XML through MSXML, a COM library: the calling thread needs
  COM, which a server thread or a console program has not started. True when this
  call started it and ComLeave must end it. }
function ComEnter: boolean;
begin
  Result := Succeeded(CoInitializeEx(nil, COINIT_MULTITHREADED));
end;

/// Ends the COM apartment ComEnter started, when it did.
procedure ComLeave(AEntered: boolean);
begin
  if AEntered then
    CoUninitialize;
end;
{$ENDIF}

{ TRALDBFireDAC }

procedure TRALDBFireDAC.Conectar;
begin
  if FConnector.Connected then
    Exit;

  FConnector.Params.Clear;
  FConnector.Params.Add(string('DriverID=' + FindProtocol));
  FConnector.Params.Add(string('Database=' + Database));
  FConnector.Params.Add(string('Server=' + Hostname));
  if Username <> '' then
    FConnector.Params.Add(string('User_Name=' + Username));
  if Password <> '' then
    FConnector.Params.Add(string('Password=' + Password));
  if Port <> 0 then
    FConnector.Params.Add('Port=' + IntToStr(Port));
  FConnector.LoginPrompt := False;

  { Connection charset: what the user asked for, or the database default.
    Without it Firebird refuses accented text with "Malformed string" - the
    StringFormat=Unicode below only applies to SQLite. }
  if CharacterSet <> '' then
    FConnector.Params.Add(string('CharacterSet=' + CharacterSet))
  else if DatabaseType = dtFirebird then
    FConnector.Params.Add('CharacterSet=UTF8');

  if DatabaseType = dtSQLite then begin
    { FireDAC opens SQLite in shared-cache mode by default: two connections of
      the same process then lock whole tables, and a writer that meets a lock
      fails at once with "database table is locked" instead of waiting the busy
      timeout, as it does across processes. }
    FConnector.Params.Add('SharedCache=False');
    FConnector.Params.Add('LockingMode=Normal');
    FConnector.Params.Add('OpenMode=CreateUTF8');
    FConnector.Params.Add('StringFormat=Unicode');
  end;

  ApplyConnectionParams(FConnector.Params);

  FConnector.BeforeConnect := OnConnBeforeConnect;
  FConnector.AfterConnect := OnConnAfterConnect;
  FConnector.OnError := OnConnError;

  {$IFDEF DELPHIXE4UP}
  { once per driver: Conectar runs again on every reconnect (the pool does it
    for a connection that dropped), and FireDAC keeps every link in its own
    driver list }
  if FPhysLink = nil then
  begin
    if FindProtocol = 'PG' then
      FPhysLink := TFDPhysPgDriverLink.Create(nil)
    else if FindProtocol = 'FB' then
      FPhysLink := TFDPhysFBDriverLink.Create(nil)
    else if FindProtocol = 'MySQL' then
      FPhysLink := TFDPhysMySQLDriverLink.Create(nil)
    else if FindProtocol = 'SQLite' then
      FPhysLink := TFDPhysSQLiteDriverLink.Create(nil);
  end;

  FPhysLink.VendorLib := string(LibLocation);
  try
    FConnector.Open;
  except
    on e: Exception do
    begin
      if Assigned(OnErrorConnect) then
        OnErrorConnect(FConnector, StringRAL(e.Message), Request);
      raise;
    end;
  end;
  {$ENDIF}
end;

function TRALDBFireDAC.FindProtocol: StringRAL;
begin
  case DatabaseType of
    dtFirebird:
      Result := 'FB';
    dtSQLite:
      Result := 'SQLite';
    dtMySQL:
      Result := 'MySQL';
    dtPostgreSQL:
      Result := 'PG';
  end;
end;

function TRALDBFireDAC.GetDriverType: TRALDBDriverType;
begin
  Result := qtFiredac;
end;

function TRALDBFireDAC.GetFieldTable(ADataset: TDataSet; AFieldIndex: IntegerRAL): StringRAL;
begin
  Result := StringRAL({$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF}(ADataset).GetFieldColumn(ADataset.Fields[AFieldIndex]).OriginTabName);
end;

constructor TRALDBFireDAC.Create;
begin
  inherited;
  FConnector := {$IFDEF DELPHIXE4UP}TFDConnection{$ELSE}TADConnection{$ENDIF}.Create(nil);
end;

destructor TRALDBFireDAC.Destroy;
begin
  {$IFDEF DELPHIXE4UP}
  if assigned(FPhysLink) then
    FreeAndNil(FPhysLink);
  {$ENDIF}
  FreeAndNil(FConnector);
  inherited Destroy;
end;

procedure TRALDBFireDAC.Disconnect;
begin
  if FConnector.Connected then
    FConnector.Close;
end;

{ Connected - and with it configured - on the way out: DriverID, Database and
  the credentials are only applied by Conectar, which nothing calls before
  with the pool off (the default). Conectar returns at once when it is open. }
function TRALDBFireDAC.GetNativeConnection: TComponent;
begin
  Result := GetConnector;
end;

function TRALDBFireDAC.GetConnector: {$IFDEF DELPHIXE4UP}TFDConnection{$ELSE}TADConnection{$ENDIF};
begin
  Conectar;
  Result := FConnector;
end;

function TRALDBFireDAC.IsConnected: boolean;
begin
  Result := FConnector.Connected;
end;

function TRALDBFireDAC.NewNativeQuery: TDataSet;
begin
  Conectar;
  Result := NewQuery('', nil);
end;

procedure TRALDBFireDAC.ResetSession;
begin
  { with the default TxOptions.AutoCommit there is nothing pending, so this only
    fires when the application opened a transaction of its own and left it behind }
  if FConnector.Connected and FConnector.InTransaction then
    FConnector.Rollback;
end;

function TRALDBFireDAC.NewMemDataset(AParams: TParams): TDataSet;
begin
  Result := {$IFDEF DELPHIXE4UP}TFDMemTable{$ELSE}TADMemTable{$ENDIF}.Create(nil);
  try
    AddOutputDefs(AParams, Result.FieldDefs);
    {$IFDEF DELPHIXE4UP}TFDMemTable{$ELSE}TADMemTable{$ENDIF}(Result).CreateDataSet;
  except
    FreeAndNil(Result);
    raise;
  end;
end;

procedure TRALDBFireDAC.OnConnAfterConnect(ASender: TObject);
begin
  if Assigned(OnAfterConnect) then
    OnAfterConnect(ASender, Request);
end;

procedure TRALDBFireDAC.OnConnBeforeConnect(ASender: TObject);
begin
  if Assigned(OnBeforeConnect) then
    OnBeforeConnect(ASender, Request);
end;

procedure TRALDBFireDAC.OnConnError(ASender: TObject;
      {$IFDEF DELPHIXE4UP}AInitiator: TObject{$ELSE}const AInitiator: IADStanObject{$ENDIF};
      var AException: Exception);
begin
  if Assigned(OnErrorConnect) then
    OnErrorConnect(ASender, StringRAL(AException.Message), Request);
end;

procedure TRALDBFireDAC.OnQueryError(ASender: TObject;
      {$IFDEF DELPHIXE4UP}AInitiator: TObject{$ELSE}const AInitiator: IADStanObject{$ENDIF};
      var AException: Exception);
begin
  if Assigned(OnErrorQuery) then
    OnErrorQuery(ASender, StringRAL(AException.Message), Request);
end;

{ The query a request runs, with its params - freed right here when any of that
  fails (an unknown param, a value that does not convert, a statement the
  server refuses), since nobody else holds it yet and the pool keeps the
  connection alive. AParams may be nil (TestConnection). }
function TRALDBFireDAC.NewQuery(const ASQL: StringRAL; AParams: TParams):
  {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
var
  vInt: integer;
  vParam: {$IFDEF DELPHIXE4UP}TFDParam{$ELSE}TADParam{$ENDIF};
begin
  Result := {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF}.Create(nil);
  try
    Result.Connection := FConnector;
    Result.OnError := OnQueryError;
    Result.SQL.Text := string(ASQL);
    if AParams <> nil then
      for vInt := 0 to Pred(AParams.Count) do
      begin
        vParam := Result.ParamByName(AParams.Items[vInt].Name);
        vParam.DataType := AParams.Items[vInt].DataType;
        // ptUnknown keeps what FireDAC assumes, as before directions travelled
        if AParams.Items[vInt].ParamType <> ptUnknown then
          vParam.ParamType := AParams.Items[vInt].ParamType;
        if (not AParams.Items[vInt].IsNull) and
           not (AParams.Items[vInt].ParamType in [ptOutput, ptResult]) then
          vParam.Value := AParams.Items[vInt].Value;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TRALDBFireDAC.OpenCompatible(ASQL: StringRAL; AParams: TParams): TDataset;
var
  vQuery: {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
begin
  Conectar;

  vQuery := NewQuery(ASQL, AParams);
  try
    vQuery.FetchOptions.Unidirectional := True;
    vQuery.Open;
  except
    vQuery.Free;
    raise;
  end;
  Result := vQuery;
end;

function TRALDBFireDAC.OpenOrExecSQL(ASQL: StringRAL; AParams: TParams;
  var ARowsAffected: Int64RAL): TDataset;
var
  vQuery: {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
begin
  Conectar;
  Result := nil;
  ARowsAffected := 0;
  vQuery := NewQuery(ASQL, AParams);
  try
    { every row now: the connection runs other statements (the outputs, the
      commit) before the answer reads them }
    vQuery.FetchOptions.Mode := fmAll;
    if vQuery.OpenOrExecute then
      Result := vQuery
    else
    begin
      ARowsAffected := vQuery.RowsAffected;
      ReadOutputs(vQuery, AParams);
      if not FConnector.InTransaction then
        FConnector.Commit;
      FreeAndNil(vQuery);
    end;
  except
    vQuery.Free;
    raise;
  end;
end;

function TRALDBFireDAC.OpenNative(ASQL: StringRAL; AParams: TParams): TDataset;
var
  vQuery: {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
begin
  Conectar;

  vQuery := NewQuery(ASQL, AParams);
  try
    vQuery.Open;
  except
    vQuery.Free;
    raise;
  end;
  Result := vQuery;
end;

procedure TRALDBFireDAC.SaveToStream(ADataset: TDataset; AStream: TStream;
  var AContentType: StringRAL; var ANative: boolean);
var
  vFdFormat: {$IFDEF DELPHIXE4UP}TFDStorageFormat{$ELSE}TADStorageFormat{$ENDIF};
  {$IFDEF MSWINDOWS}
  vCom: boolean;
  {$ENDIF}
begin
  inherited;
  if Pos(StringRAL(rctAPPLICATIONJSON), AContentType) > 0 then
    vFdFormat := {$IFDEF DELPHIXE4UP}sfJSON{$ELSE}sfAuto{$ENDIF}
  else if Pos(StringRAL('xml'), AContentType) > 0 then
  begin
    vFdFormat := sfXML;
    AContentType := rctAPPLICATIONXML;
  end
  else
    vFdFormat := sfBinary;

  AStream.Size := 0;
  {$IFDEF MSWINDOWS}
  vCom := (vFdFormat = sfXML) and ComEnter;
  try
  {$ENDIF}
    {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF}(ADataset).SaveToStream(AStream, vFdFormat);
  {$IFDEF MSWINDOWS}
  finally
    ComLeave(vCom);
  end;
  {$ENDIF}
  AStream.Position := 0;
end;

class function TRALDBFireDAC.DatabaseName: StringRAL;
begin
  {$IFDEF DELPHIXE4UP}
    Result := 'FireDAC';
  {$ELSE}
    Result := 'AnyDAC';
  {$ENDIF}
end;

class function TRALDBFireDAC.PackageDependency: StringRAL;
begin
  Result := '';
end;

function TRALDBFireDAC.CanExportNative: boolean;
begin
  Result := True;
end;

procedure TRALDBFireDAC.ExecSQL(ASQL: StringRAL; AParams: TParams;
  var ARowsAffected: Int64RAL; var ALastInsertId: Int64RAL);
var
  vQuery: {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
begin
  Conectar;

  ALastInsertId := 0;
  ARowsAffected := 0;

  vQuery := NewQuery(ASQL, AParams);
  try
    vQuery.ExecSQL;

    ARowsAffected := vQuery.RowsAffected;
    ReadOutputs(vQuery, AParams);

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

    // inside StartTransaction the statement waits for the Commit
    if not FConnector.InTransaction then
      FConnector.Commit;
  finally
    FreeAndNil(vQuery);
  end;
end;

procedure TRALDBFireDAC.ReadOutputs(AQuery: {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF};
  AParams: TParams);
var
  vInt: integer;
  vNative: {$IFDEF DELPHIXE4UP}TFDParam{$ELSE}TADParam{$ENDIF};
begin
  if AParams = nil then
    Exit;
  for vInt := 0 to Pred(AParams.Count) do
  begin
    if not (AParams.Items[vInt].ParamType in [ptOutput, ptInputOutput, ptResult]) then
      Continue;
    vNative := AQuery.Params.FindParam(AParams.Items[vInt].Name);
    if vNative = nil then
      Continue;
    if vNative.IsNull then
      AParams.Items[vInt].Clear
    else
      AParams.Items[vInt].Value := vNative.Value;
  end;
end;

procedure TRALDBFireDAC.StartTransaction;
begin
  Conectar;
  FConnector.StartTransaction;
end;

procedure TRALDBFireDAC.Commit;
begin
  if FConnector.Connected and FConnector.InTransaction then
    FConnector.Commit;
end;

procedure TRALDBFireDAC.Rollback;
begin
  if FConnector.Connected and FConnector.InTransaction then
    FConnector.Rollback;
end;

function TRALDBFireDAC.InTransaction: boolean;
begin
  Result := FConnector.Connected and FConnector.InTransaction;
end;

function TRALDBFireDAC.NextResultSet(ADataset: TDataSet): boolean;
begin
  // a MySQL call with two selects, a PostgreSQL procedure answering refcursors
  Result := False;
  if ADataset is {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF} then
  begin
    {$IFDEF DELPHIXE4UP}TFDQuery{$ELSE}TADQuery{$ENDIF}(ADataset).NextRecordSet;
    Result := ADataset.Active;
  end;
end;

initialization
  RegisterClass(TRALDBFireDAC);
  RegisterDatabase(TRALDBFireDAC);

finalization
  UnregisterDatabase(TRALDBFireDAC);

end.
