{ RALMigRDWClient - written by the PascalRAL migrator.

  What the client code of REST DataWare uses on its database connection and
  remote datasets, on top of the RAL ones:

    RESTDWDataBase1.PoolerService := '10.0.0.1';
    RESTDWDataBase1.Active := True;
    if not RESTDWClientSQL1.ApplyUpdates(vError) then ...

  They are class helpers: a unit sees them when this one is in its uses. The unit
  belongs to the project: change it, or replace each use with the RAL property it
  names and leave it out. }
unit RALMigRDWClient;

{$IFDEF FPC}
  {$mode Delphi}{$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, DB,
  RALTypes, RALAuthentication, RALClient, RALIndyClient, RALResponse, RALDBConnection, RALStorage, RALStorageBIN,
  RALStorageTypes, RALDBSQLCache, RALJson, RALMigRDWAddress,
  {$IFDEF FPC}
  RALDBBufDataset;
  {$ELSE}
  RALDBFiredacMemTable;
  {$ENDIF}

const
  trHttp = RALMigRDWAddress.trHttp;
  trHttps = RALMigRDWAddress.trHttps;

const
  { ApplyUpdates(Error), ExecSQL(Error) and ExecProc(Error) that failed: REST DataWare gave
    False and, with RaiseErrors, raised too; RESTDW2RAL only gave False. An Open with no
    OnGetDataError: RDW always raised, RESTDW2RAL only with RaiseErrors. The migrator writes
    here the one of the project. }
  RDWRaisesWithError = True;

type
  /// The remote dataset of the compiler: over the FireDAC memtable or TBufDataset.
  TRALMigRDWDataSet = {$IFDEF FPC}TRALDBBufDataset{$ELSE}TRALDBFDMemTable{$ENDIF};

  TTypeRequest = RALMigRDWAddress.TTypeRequest;

  TMassiveType = (mtMassiveCache, mtMassiveObject);

  { The datasets whose pending changes go to the server together, in one
    transaction: DataBase.ApplyUpdates(Cache, Error, Message). A dataset joins it by
    its MassiveCache property }
  TDWMassiveCache = class(TComponent)
  private
    { The statements of the changes, in the order they were made: they are kept when a
      dataset opens again, as the detail does when its master moves }
    FCommands: TRALDBSQLCache;
    FDataSets: TList;
    FError: string;
    FMassiveType: TMassiveType;
    FReflectChanges: Boolean;
  protected
    procedure CommandAnswers(ACache: TRALDBSQLCache; AFirst, ACount: IntegerRAL);
    procedure Notification(AComponent: TComponent; AOperation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    /// Gives up the changes that were not sent.
    procedure Clear;
    /// Records changed and not sent yet.
    function MassiveCount: Integer;
    property MassiveType: TMassiveType read FMassiveType write FMassiveType;
    /// Reads the datasets again after the changes went to the server.
    property ReflectChanges: Boolean read FReflectChanges write FReflectChanges;
  end;
  TRESTDWMassiveCache = TDWMassiveCache;

  TRALMigRDWBeforeConnect = procedure(Sender: TComponent) of object;
  /// The order of SortFields, which RESTDW2RAL applied to the rows in memory.
  TRALMigRDWSortOrder = (soAsc, soDesc);
  TRALMigRDWSortCaseSens = (scYes, scNo);

  TRALMigRDWResult = procedure(Sucess: Boolean; const Error: string) of object;

  { What RDW kept in the component and RAL has no place for. It is a child of the
    component, and dies with it }
  TRALMigRDWEvents = array[0..16] of TDataSetNotifyEvent;

  /// What a field of the form has, set aside while the rows come in.
  TRALMigRDWFieldEvents = record
    Field: TField;
    OnChange: TFieldNotifyEvent;
    OnValidate: TFieldNotifyEvent;
    ReadOnly: Boolean;
  end;

  TRALMigRDWState = class(TComponent)
  private
    // connection
    FActive: Boolean;
    FConnectError: string;
    FConnecting: Boolean;
    FContext: string;
    FDataRoute: string;
    FOnBeforeConnect: TRALMigRDWBeforeConnect;
    FOnConnection: TRALMigRDWResult;
    FPooler: string;
    FStorage: TRALStorageLink;
    // dataset
    FAutoCommit: Boolean;
    FAutoSort: Boolean;
    FAutoRefresh: Boolean;
    FCaptured: TRALDBSQLCache;
    FCascade: Boolean;
    /// What ExecSQL kept for ApplyUpdates (MassiveType = mtMassiveObject).
    FCommands: TRALDBSQLCache;
    { The states of the datasets that have this one in MasterDataSet }
    FDetails: TList;
    FEvents: TRALMigRDWEvents;
    FFieldEvents: array of TRALMigRDWFieldEvents;
    FHooked: Boolean;
    /// The key of FKeysSQL, one field a line.
    FKeys: TStringList;
    FKeysSQL: string;
    { No UpdateTableName: what is edited stays in the memory, as in RDW }
    FLocal: Boolean;
    FMassiveCache: TDWMassiveCache;
    FMaster: TRALMigRDWState;
    FMasterFields: string;
    FMassiveType: TMassiveType;
    FMuted: Integer;
    FOldBeforeDelete: TDataSetNotifyEvent;
    FOldBeforePost: TDataSetNotifyEvent;
    FOldClose: TDataSetNotifyEvent;
    FOldDelete: TDataSetNotifyEvent;
    FOldPost: TDataSetNotifyEvent;
    FOldScroll: TDataSetNotifyEvent;
    FOldError: TRALDBTableOnError;
    FOpenError: string;
    FOnGetDataError: TRALMigRDWResult;
    FPending: Integer;
    FQuiet: Integer;
    FRaiseErrors: Boolean;
    /// CacheUpdateRecords = False: each change is sent at once.
    FNoCache: Boolean;
    FRelation: TStringList;
    FSequenceField: string;
    FSequenceName: string;
    /// The form of the statement that asks for the next value, once it worked.
    FSequenceSQL: string;
    FSortCaseSens: TRALMigRDWSortCaseSens;
    FSortFields: string;
    FSortOrder: TRALMigRDWSortOrder;
    procedure AfterClose(ADataSet: TDataSet);
    procedure AfterDelete(ADataSet: TDataSet);
    procedure AfterPost(ADataSet: TDataSet);
    procedure AfterScroll(ADataSet: TDataSet);
    procedure BeforeDelete(ADataSet: TDataSet);
    procedure BeforePost(ADataSet: TDataSet);
    { The statement of the change about to be made, and its way to the cache once it was }
    procedure Capture(const AStatement: StringRAL);
    procedure Captured;
    procedure CatchError(Sender: TObject; AException: StringRAL);
    procedure CommandAnswers(ACache: TRALDBSQLCache; AFirst, ACount: IntegerRAL);
    procedure DeleteDetails;
    procedure Hook;
    { Gives the params of the details the values of the current record and opens again
      the ones that changed }
    procedure OpenDetails;
    /// The params MasterFields links, before the request.
    procedure TakeFromMaster;
    procedure SetMaster(AValue: TRALMigRDWState);
    { Between Mute and Unmute the events of the dataset and of its fields are quiet:
      RDW fired none of them for the rows that come from the server }
    procedure Mute;
    procedure SwapEvents;
    procedure Unmute;
    { Watch keeps the errors the dataset only tells to OnError, until Unwatch }
    procedure RaiseWatched;
    { What OnConnection of RDW told: each command, and whether it went well }
    procedure Tell(const AError, ADone: string);
    procedure Unwatch;
    procedure Watch;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

  TRALMigRDWConnectionHelper = class helper for TRALDBConnection
  private
    function GetActive: Boolean;
    function GetConnectTimeOut: Integer;
    function GetDataRoute: string;
    function GetLogin: string;
    function GetOnBeforeConnect: TRALMigRDWBeforeConnect;
    function GetOnConnection: TRALMigRDWResult;
    function GetPassword: string;
    function GetPoolerName: string;
    function GetPoolerPort: Integer;
    function GetPoolerService: string;
    function GetRequestTimeOut: Integer;
    function GetServerContext: string;
    function GetTypeRequest: TTypeRequest;
    procedure SetActive(AValue: Boolean);
    procedure SetAddress(const AHost: string; APort: Integer; ASSL: Boolean);
    procedure SetConnectTimeOut(AValue: Integer);
    procedure SetDataRoute(const AValue: string);
    procedure SetLogin(const AValue: string);
    procedure SetOnBeforeConnect(const AValue: TRALMigRDWBeforeConnect);
    procedure SetOnConnection(const AValue: TRALMigRDWResult);
    procedure SetPassword(const AValue: string);
    procedure SetPoolerName(const AValue: string);
    procedure SetPoolerPort(AValue: Integer);
    procedure SetPoolerService(const AValue: string);
    procedure SetRequestTimeOut(AValue: Integer);
    procedure SetServerContext(const AValue: string);
    procedure SetTypeRequest(AValue: TTypeRequest);
  public
    /// The client of the connection, created when there is none.
    function RDWClient: TRALClient;
    /// Its Basic authentication, created when there is none.
    function RDWLogin: TRALClientBasicAuth;
    function RDWState: TRALMigRDWState;
    /// The storage of the datasets linked by DataBase.
    function RDWStorage: TRALStorageLink;
    procedure Close;
    procedure Open;

    { The pending changes of the datasets in one transaction of the server }
    procedure ApplyUpdates(const ADataSets: array of TObject; var AError: Boolean;
      var AMessage: string); overload;
    procedure ApplyUpdates(ACache: TDWMassiveCache; var AError: Boolean;
      var AMessage: string); overload;
    /// The same, raising the error.
    procedure ApplyUpdates(ACache: TDWMassiveCache); overload;
    procedure OpenDatasets(const ADataSets: array of TObject); overload;
    procedure OpenDatasets(const ADataSets: array of TObject; var AError: Boolean;
      var AMessage: string; ABinary: Boolean = True); overload;
    function GetFieldNames(ATable: string; var ANames: TStringList): Boolean;
    function GetKeyFieldNames(ATable: string; var ANames: TStringList): Boolean;
    function GetTableNames(var ANames: TStringList): Boolean;

    { True asks the server whether the pooler answers, as RDW did; an error goes to
      OnConnection, or is raised when it has no handler }
    property Active: Boolean read GetActive write SetActive;
    property Connected: Boolean read GetActive write SetActive;
    property ConnectTimeOut: Integer read GetConnectTimeOut write SetConnectTimeOut;
    property DataRoute: string read GetDataRoute write SetDataRoute;
    property Login: string read GetLogin write SetLogin;
    property Password: string read GetPassword write SetPassword;
    /// 'Class.Pooler' of the server: the ModuleRoute.
    property PoolerName: string read GetPoolerName write SetPoolerName;
    property PoolerPort: Integer read GetPoolerPort write SetPoolerPort;
    property PoolerService: string read GetPoolerService write SetPoolerService;
    property RequestTimeOut: Integer read GetRequestTimeOut write SetRequestTimeOut;
    property ServerContext: string read GetServerContext write SetServerContext;
    property TypeRequest: TTypeRequest read GetTypeRequest write SetTypeRequest;
    property OnBeforeConnect: TRALMigRDWBeforeConnect read GetOnBeforeConnect write SetOnBeforeConnect;
    property OnConnection: TRALMigRDWResult read GetOnConnection write SetOnConnection;
  end;

  TRALMigRDWDataSetHelper = class helper for {$IFDEF FPC}TRALDBBufDataset{$ELSE}TRALDBFDMemTable{$ENDIF}
  private
    function GetAutoCommitData: Boolean;
    function GetAutoRefresh: Boolean;
    function GetDataBase: TRALDBConnection;
    function GetAutoSort: Boolean;
    function GetCacheUpdates: Boolean;
    function GetIsActive: Boolean;
    function GetLastError: string;
    function GetMassiveCache: TDWMassiveCache;
    function GetMassiveType: TMassiveType;
    function GetOnGetDataError: TRALMigRDWResult;
    function GetMasterCascade: Boolean;
    function GetMasterDataSet: TRALMigRDWDataSet;
    function GetMasterFields: string;
    function GetRaiseErrors: Boolean;
    function GetRelationFields: TStringList;
    function GetSequenceField: string;
    function GetSequenceName: string;
    function GetSortCaseSens: TRALMigRDWSortCaseSens;
    function GetSortFields: string;
    function GetSortOrder: TRALMigRDWSortOrder;
    function GetTableName: string;
    function GetUpdateTableName: string;
    procedure SetAutoCommitData(AValue: Boolean);
    procedure SetAutoRefresh(AValue: Boolean);
    procedure SetDataBase(AValue: TRALDBConnection);
    procedure SetAutoSort(AValue: Boolean);
    procedure SetCacheUpdates(AValue: Boolean);
    procedure SetIsActive(AValue: Boolean);
    procedure SetMassiveCache(AValue: TDWMassiveCache);
    procedure SetMassiveType(AValue: TMassiveType);
    procedure SetMasterCascade(AValue: Boolean);
    procedure SetMasterDataSet(AValue: TRALMigRDWDataSet);
    procedure SetMasterFields(const AValue: string);
    procedure SetOnGetDataError(const AValue: TRALMigRDWResult);
    procedure SetRaiseErrors(AValue: Boolean);
    procedure SetRelationFields(AValue: TStringList);
    procedure SetSequenceField(const AValue: string);
    procedure SetSequenceName(const AValue: string);
    procedure SetSortCaseSens(AValue: TRALMigRDWSortCaseSens);
    procedure SetSortFields(const AValue: string);
    procedure SetSortOrder(AValue: TRALMigRDWSortOrder);
    procedure SetTableName(const AValue: string);
    procedure SetUpdateTableName(const AValue: string);
    procedure ApplySort;
    function CanRefresh: Boolean;
    /// False when the connection failed, which OnConnection already told.
    function Connect: Boolean;
    { For what writes: the failure is raised, or the caller would think it was done }
    procedure ConnectOrFail;
    procedure DoApply;
    procedure DoExec;
    { The key comes from the server and the changes are written by it: RDW did not
      compare the other columns }
    procedure FindKeys;
    /// Whether the form has fields of its own for this dataset.
    function HasFormFields: Boolean;
    procedure LoadIntoFormFields;
    procedure SetLocal(AValue: Boolean);
    function Failed(const AMessage: string): Boolean;
    function FailedWithError(const AMessage: string): Boolean;
  public
    function RDWState: TRALMigRDWState;
    procedure ApplyUpdates; overload;
    function ApplyUpdates(var AError: string; AReleaseCache: Boolean = True): Boolean; overload;
    procedure ExecSQL; overload;
    function ExecSQL(var AError: string): Boolean; overload;
    /// The stored procedure of StoredProcName; its outputs come back in Params.
    procedure ExecProc; overload;
    function ExecProc(var AError: string): Boolean; overload;
    /// Opens a SELECT and executes anything else.
    procedure ExecOrOpen;
    /// Executes and answers the generated key.
    function InsertMySQLReturnID: Integer;
    procedure Open; overload;
    procedure Open(ASQL: string); overload;
    { Opens the rows of a JSON text, an array of objects or one object, without asking the
      server. The fields it does not have yet are text }
    procedure OpenJson(const AJson: string);
    /// Gives up the changes that were not sent.
    procedure ClearMassive;
    /// Records changed and not sent yet.
    function MassiveCount: Integer;
    { The next value of SequenceName: a generator of Firebird or a sequence of
      PostgreSQL, as in RDW. False when the database has neither }
    function NextOfSequence(out AValue: Int64): Boolean;
    function ParamCount: Integer;
    /// Asks the server for the rows again and goes back to the same position.
    procedure Refresh;
    /// Refresh, with the name RESTDW2RAL gives it.
    procedure RefreshData;

    property Active: Boolean read GetIsActive write SetIsActive;
    /// Sends each Post and Delete at once, without ApplyUpdates.
    property AutoCommitData: Boolean read GetAutoCommitData write SetAutoCommitData;
    /// Sorts by SortFields after each opening.
    property AutoSortOnOpen: Boolean read GetAutoSort write SetAutoSort;
    /// False sends each Post and Delete at once, as AutoCommitData does.
    property CacheUpdateRecords: Boolean read GetCacheUpdates write SetCacheUpdates;
    /// Why the last operation failed, '' when it did not.
    property LastError: string read GetLastError;
    /// The fields that sort the rows in memory, separated by ';'.
    property SortFields: string read GetSortFields write SetSortFields;
    { TBufDataset does not take the direction nor the case: there the order is always
      ascending and case sensitive }
    property SortOrder: TRALMigRDWSortOrder read GetSortOrder write SetSortOrder;
    property SortCaseSens: TRALMigRDWSortCaseSens read GetSortCaseSens write SetSortCaseSens;
    property AutoRefreshAfterCommit: Boolean read GetAutoRefresh write SetAutoRefresh;
    /// RALConnection, with the storage of the connection when the dataset has none.
    property DataBase: TRALDBConnection read GetDataBase write SetDataBase;
    /// The changes go with the ones of the other datasets of the cache.
    property MassiveCache: TDWMassiveCache read GetMassiveCache write SetMassiveCache;
    { mtMassiveObject keeps what ExecSQL runs, and ApplyUpdates sends it all in one
      transaction, before the changes of the records }
    property MassiveType: TMassiveType read GetMassiveType write SetMassiveType;
    { The dataset whose current record gives the params: RelationFields has the lines
      'field of the master=param', and a param with the name of a field needs none }
    property MasterDataSet: TRALMigRDWDataSet read GetMasterDataSet write SetMasterDataSet;
    { The fields of the master, separated by ';', that give the params with their names.
      The rows of a dataset that has it are not deleted with the master, as in RESTDW2RAL }
    property MasterFields: string read GetMasterFields write SetMasterFields;
    /// Deleting a record of the master deletes the rows of its details.
    property MasterCascadeDelete: Boolean read GetMasterCascade write SetMasterCascade;
    property RelationFields: TStringList read GetRelationFields write SetRelationFields;
    /// The field that takes the next value of SequenceName in a new record.
    property SequenceField: string read GetSequenceField write SetSequenceField;
    property SequenceName: string read GetSequenceName write SetSequenceName;
    /// Reads the rows again after the changes went, to show what the database filled.
    property ReflectChanges: Boolean read GetAutoRefresh write SetAutoRefresh;
    { True, the default as in RDW: ApplyUpdates(Error) and ExecSQL(Error) raise the
      error besides answering False }
    property RaiseErrors: Boolean read GetRaiseErrors write SetRaiseErrors;
    /// The whole table: its SELECT and the table the changes are written to.
    property TableName: string read GetTableName write SetTableName;
    property UpdateTableName: string read GetUpdateTableName write SetUpdateTableName;
    property OnGetDataError: TRALMigRDWResult read GetOnGetDataError write SetOnGetDataError;
  end;

implementation

function StateOf(AComponent: TComponent): TRALMigRDWState;
var
  vInt: Integer;
begin
  for vInt := 0 to AComponent.ComponentCount - 1 do
    if AComponent.Components[vInt] is TRALMigRDWState then
    begin
      Result := TRALMigRDWState(AComponent.Components[vInt]);
      Exit;
    end;
  Result := TRALMigRDWState.Create(AComponent);
end;

{ why AResponse is not an answer of the server, '' when it is one }
function ResponseError(AResponse: TRALResponse): string;
begin
  Result := '';
  if AResponse.TransportError <> rteNone then
    Result := 'Invalid connection'
  else if AResponse.StatusCode = 401 then
    Result := 'HTTP/1.1 401 Unauthorized'
  else if AResponse.StatusCode = 404 then
    Result := 'Pooler not found'
  else if AResponse.StatusCode >= 400 then
    Result := Trim('HTTP ' + IntToStr(AResponse.StatusCode) + ' ' + string(AResponse.ResponseText));
end;

{ TRALMigRDWState }

constructor TRALMigRDWState.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FRaiseErrors := True;
  FCascade := True;
  FAutoSort := True;
end;

destructor TRALMigRDWState.Destroy;
begin
  FreeAndNil(FCommands);
  FreeAndNil(FKeys);
  FreeAndNil(FCaptured);
  SetMaster(nil);
  while (FDetails <> nil) and (FDetails.Count > 0) do
    TRALMigRDWState(FDetails[0]).SetMaster(nil);
  FreeAndNil(FDetails);
  FreeAndNil(FRelation);
  inherited Destroy;
end;

procedure TRALMigRDWState.SetMaster(AValue: TRALMigRDWState);
begin
  if AValue = FMaster then
    Exit;
  if FMaster <> nil then
    FMaster.FDetails.Remove(Self);
  FMaster := AValue;
  if AValue = nil then
    Exit;
  if AValue.FDetails = nil then
    AValue.FDetails := TList.Create;
  AValue.FDetails.Add(Self);
  AValue.Hook;
end;

procedure TRALMigRDWState.TakeFromMaster;
var
  vNames, vName: string;
  vPos: Integer;
  vField: TField;
  vParam: TParam;
begin
  if (FMaster = nil) or not TDataSet(FMaster.Owner).Active then
    Exit;
  vNames := FMasterFields;
  while Trim(vNames) <> '' do
  begin
    vPos := Pos(';', vNames + ';');
    vName := Trim(Copy(vNames, 1, vPos - 1));
    vNames := Copy(vNames, vPos + 1, MaxInt);
    vField := TDataSet(FMaster.Owner).FindField(vName);
    vParam := TRALMigRDWDataSet(Owner).Params.FindParam(vName);
    if (vField = nil) or (vParam = nil) then
      Continue;
    if vField.DataType = ftAutoInc then
      vParam.DataType := ftInteger
    else
      vParam.DataType := vField.DataType;
    if vField.IsNull then
      vParam.Clear
    else
      vParam.Value := vField.Value;
  end;
end;

procedure TRALMigRDWState.OpenDetails;
var
  vInt, vPar: Integer;
  vMaster, vDetail: TRALMigRDWDataSet;
  vRelation: TStrings;
  vChanged: Boolean;

  { MasterFields, when the project has it, says which fields go down }
  function Goes(const AParam: string): Boolean;
  var
    vList: string;
  begin
    vList := StringReplace(vDetail.MasterFields, ' ', '', [rfReplaceAll]);
    Result := (vList = '') or (Pos(';' + UpperCase(AParam) + ';', ';' + UpperCase(vList) + ';') > 0);
  end;

  procedure Link(const AField, AParam: string);
  var
    vField: TField;
    vParam: TParam;
  begin
    vField := vMaster.FindField(AField);
    vParam := vDetail.Params.FindParam(AParam);
    if (vField = nil) or (vParam = nil) then
      Exit;
    if (vParam.IsNull = vField.IsNull) and (vField.IsNull or (vParam.AsString = vField.AsString)) then
      Exit;
    vChanged := True;
    if vField.DataType = ftAutoInc then
      vParam.DataType := ftInteger
    else
      vParam.DataType := vField.DataType;
    if vField.IsNull then
      vParam.Clear
    else
      vParam.Value := vField.Value;
  end;

begin
  if FDetails = nil then
    Exit;
  vMaster := TRALMigRDWDataSet(Owner);
  for vInt := 0 to FDetails.Count - 1 do
  begin
    vDetail := TRALMigRDWDataSet(TRALMigRDWState(FDetails[vInt]).Owner);
    // RESTDW2RAL, the one with MasterFields, only refreshed the detail that was open
    if (Trim(vDetail.MasterFields) <> '') and not (vDetail.Active and vMaster.Active) then
      Continue;
    // it has nothing to ask the server yet
    if (Trim(vDetail.SQL.Text) = '') and (vDetail.StoredProcName = '') and not vDetail.Active then
      Continue;
    if not vMaster.Active then
    begin
      vDetail.Active := False;
      Continue;
    end;
    vChanged := not vDetail.Active;
    vRelation := vDetail.RelationFields;
    for vPar := 0 to vRelation.Count - 1 do
      Link(Trim(vRelation.Names[vPar]), Trim(Copy(vRelation[vPar], Pos('=', vRelation[vPar]) + 1, MaxInt)));
    for vPar := 0 to vDetail.Params.Count - 1 do
      if Goes(vDetail.Params[vPar].Name) then
        Link(vDetail.Params[vPar].Name, vDetail.Params[vPar].Name);
    if not vChanged then
      Continue;
    vDetail.Active := False;
    vDetail.Active := True;
  end;
end;

{ a failure is raised by Commit itself }
procedure TRALMigRDWState.CommandAnswers(ACache: TRALDBSQLCache; AFirst, ACount: IntegerRAL);
begin
end;

procedure TRALMigRDWState.Watch;
begin
  FOpenError := '';
  FOldError := TRALMigRDWDataSet(Owner).OnError;
  TRALMigRDWDataSet(Owner).OnError := CatchError;
end;

procedure TRALMigRDWState.Tell(const AError, ADone: string);
begin
  if (FQuiet > 0) or not Assigned(FOnConnection) then
    Exit;
  if AError <> '' then
    FOnConnection(False, AError)
  else
    FOnConnection(True, ADone);
end;

procedure TRALMigRDWState.Unwatch;
begin
  TRALMigRDWDataSet(Owner).OnError := FOldError;
end;

procedure TRALMigRDWState.RaiseWatched;
begin
  if FOpenError = '' then
    Exit;
  if Assigned(FOldError) then
    FOldError(Owner, StringRAL(FOpenError));
  raise Exception.Create(FOpenError);
end;

procedure TRALMigRDWState.Hook;
var
  vDataSet: TDataSet;
begin
  if FHooked then
    Exit;
  FHooked := True;
  vDataSet := TDataSet(Owner);
  FOldBeforeDelete := vDataSet.BeforeDelete;
  FOldBeforePost := vDataSet.BeforePost;
  FOldClose := vDataSet.AfterClose;
  FOldDelete := vDataSet.AfterDelete;
  FOldPost := vDataSet.AfterPost;
  FOldScroll := vDataSet.AfterScroll;
  vDataSet.BeforeDelete := BeforeDelete;
  vDataSet.BeforePost := BeforePost;
  vDataSet.AfterClose := AfterClose;
  vDataSet.AfterDelete := AfterDelete;
  vDataSet.AfterPost := AfterPost;
  vDataSet.AfterScroll := AfterScroll;
end;

procedure TRALMigRDWState.AfterClose(ADataSet: TDataSet);
begin
  OpenDetails;
  if Assigned(FOldClose) then
    FOldClose(ADataSet);
end;

procedure TRALMigRDWState.AfterDelete(ADataSet: TDataSet);
begin
  Captured;
  if FAutoCommit or FNoCache then
    TRALMigRDWDataSet(ADataSet).ApplyUpdates;
  if Assigned(FOldDelete) then
    FOldDelete(ADataSet);
end;

procedure TRALMigRDWState.AfterPost(ADataSet: TDataSet);
begin
  Captured;
  if FAutoCommit or FNoCache then
    TRALMigRDWDataSet(ADataSet).ApplyUpdates;
  if Assigned(FOldPost) then
    FOldPost(ADataSet);
  OpenDetails;
end;

procedure TRALMigRDWState.Capture(const AStatement: StringRAL);
var
  vDataSet: TDataSet;
  vParams: TParams;
  vField: TField;
  vInt: Integer;
  vPrefix: string;
begin
  vDataSet := TDataSet(Owner);
  if FCaptured = nil then
    FCaptured := TRALDBSQLCache.Create;
  FCaptured.Clear;
  if Trim(string(AStatement)) = '' then
    Exit;
  vParams := TParams.Create;
  try
    TRALDB.ParseSQLParams(AStatement, vParams);
    for vInt := 0 to vParams.Count - 1 do
    begin
      vPrefix := '';
      vField := vDataSet.FindField(vParams[vInt].Name);
      if vField = nil then
      begin
        vField := vDataSet.FindField(Copy(vParams[vInt].Name, 5, MaxInt));
        vPrefix := UpperCase(Copy(vParams[vInt].Name, 1, 4));
      end;
      if vField = nil then
        Continue;
      vParams[vInt].DataType := vField.DataType;
      if vPrefix = 'OLD_' then
        vParams[vInt].Value := vField.OldValue
      else
        vParams[vInt].Value := vField.Value;
    end;
    FCaptured.Add(AStatement, vParams);
  finally
    FreeAndNil(vParams);
  end;
end;

procedure TRALMigRDWState.Captured;
var
  vInt: Integer;
begin
  if FMassiveCache = nil then
  begin
    Inc(FPending);
    Exit;
  end;
  if FCaptured = nil then
    Exit;
  for vInt := 0 to FCaptured.Count - 1 do
    FMassiveCache.FCommands.Add(FCaptured.SQLList[vInt].SQL, FCaptured.SQLList[vInt].Params);
  FCaptured.Clear;
end;

procedure TRALMigRDWState.AfterScroll(ADataSet: TDataSet);
begin
  OpenDetails;
  if Assigned(FOldScroll) then
    FOldScroll(ADataSet);
end;

{ the rows of the details go first: each one is written by its own ApplyUpdates }
procedure TRALMigRDWState.BeforeDelete(ADataSet: TDataSet);
begin
  if Assigned(FOldBeforeDelete) then
    FOldBeforeDelete(ADataSet);
  DeleteDetails;
  if (FMassiveCache <> nil) and not FLocal then
    with TRALMigRDWDataSet(ADataSet) do
      if Trim(UpdateSQL.DeleteSQL.Text) <> '' then
        Capture(StringRAL(UpdateSQL.DeleteSQL.Text))
      else
        Capture(RALConnection.ConstructDeleteSQL(ADataSet, UpdateTable, UpdateMode));
end;

procedure TRALMigRDWState.DeleteDetails;
var
  vInt: Integer;
  vDetail: TRALMigRDWDataSet;
begin
  if (FDetails = nil) or not FCascade then
    Exit;
  for vInt := 0 to FDetails.Count - 1 do
  begin
    vDetail := TRALMigRDWDataSet(TRALMigRDWState(FDetails[vInt]).Owner);
    { only RESTDW2RAL links by MasterFields, and there the rows of the detail were not
      deleted with the master: that is left to the constraint of the database }
    if (not vDetail.Active) or (Trim(vDetail.MasterFields) <> '') then
      Continue;
    vDetail.First;
    while not vDetail.IsEmpty do
      vDetail.Delete;
  end;
end;

procedure TRALMigRDWState.BeforePost(ADataSet: TDataSet);
var
  vField: TField;
  vValue: Int64;
  vStatement: string;
begin
  if Assigned(FOldBeforePost) then
    FOldBeforePost(ADataSet);
  if FLocal then
    Exit;
  if (ADataSet.State = dsInsert) and (FSequenceName <> '') and (FSequenceField <> '') then
  begin
    vField := ADataSet.FindField(FSequenceField);
    if (vField <> nil) and TRALMigRDWDataSet(ADataSet).NextOfSequence(vValue) then
      vField.AsString := IntToStr(vValue);
  end;
  if FMassiveCache = nil then
    Exit;
  with TRALMigRDWDataSet(ADataSet) do
    if State = dsInsert then
    begin
      vStatement := UpdateSQL.InsertSQL.Text;
      if Trim(vStatement) = '' then
        vStatement := string(RALConnection.ConstructInsertSQL(ADataSet, UpdateTable));
    end
    else
    begin
      vStatement := UpdateSQL.UpdateSQL.Text;
      if Trim(vStatement) = '' then
        vStatement := string(RALConnection.ConstructUpdateSQL(ADataSet, UpdateTable, UpdateMode));
    end;
  Capture(StringRAL(vStatement));
end;

{ changes each event of the dataset for the one kept here }
procedure TRALMigRDWState.SwapEvents;
var
  vDataSet: TDataSet;
  vNow: TRALMigRDWEvents;
begin
  vDataSet := TDataSet(Owner);
  vNow[0] := vDataSet.BeforeOpen;
  vNow[1] := vDataSet.AfterOpen;
  vNow[2] := vDataSet.BeforeClose;
  vNow[3] := vDataSet.AfterClose;
  vNow[4] := vDataSet.BeforeInsert;
  vNow[5] := vDataSet.AfterInsert;
  vNow[6] := vDataSet.BeforeEdit;
  vNow[7] := vDataSet.AfterEdit;
  vNow[8] := vDataSet.BeforePost;
  vNow[9] := vDataSet.AfterPost;
  vNow[10] := vDataSet.BeforeCancel;
  vNow[11] := vDataSet.AfterCancel;
  vNow[12] := vDataSet.BeforeDelete;
  vNow[13] := vDataSet.AfterDelete;
  vNow[14] := vDataSet.BeforeScroll;
  vNow[15] := vDataSet.AfterScroll;
  vNow[16] := vDataSet.OnNewRecord;
  vDataSet.BeforeOpen := FEvents[0];
  vDataSet.AfterOpen := FEvents[1];
  vDataSet.BeforeClose := FEvents[2];
  vDataSet.AfterClose := FEvents[3];
  vDataSet.BeforeInsert := FEvents[4];
  vDataSet.AfterInsert := FEvents[5];
  vDataSet.BeforeEdit := FEvents[6];
  vDataSet.AfterEdit := FEvents[7];
  vDataSet.BeforePost := FEvents[8];
  vDataSet.AfterPost := FEvents[9];
  vDataSet.BeforeCancel := FEvents[10];
  vDataSet.AfterCancel := FEvents[11];
  vDataSet.BeforeDelete := FEvents[12];
  vDataSet.AfterDelete := FEvents[13];
  vDataSet.BeforeScroll := FEvents[14];
  vDataSet.AfterScroll := FEvents[15];
  vDataSet.OnNewRecord := FEvents[16];
  FEvents := vNow;
end;

procedure TRALMigRDWState.Mute;
var
  vInt: Integer;
  vField: TField;
begin
  Inc(FMuted);
  if FMuted > 1 then
    Exit;
  FillChar(FEvents, SizeOf(FEvents), 0);
  SwapEvents;
  for vInt := 0 to TDataSet(Owner).Fields.Count - 1 do
  begin
    vField := TDataSet(Owner).Fields[vInt];
    // the ones the dataset made for itself go with the load
    if vField.Owner = Owner then
      Continue;
    SetLength(FFieldEvents, Length(FFieldEvents) + 1);
    with FFieldEvents[High(FFieldEvents)] do
    begin
      Field := vField;
      OnChange := vField.OnChange;
      OnValidate := vField.OnValidate;
      ReadOnly := vField.ReadOnly;
    end;
    vField.OnChange := nil;
    vField.OnValidate := nil;
    vField.ReadOnly := False;
  end;
end;

procedure TRALMigRDWState.Unmute;
var
  vInt: Integer;
begin
  Dec(FMuted);
  if FMuted > 0 then
    Exit;
  SwapEvents;
  for vInt := 0 to High(FFieldEvents) do
  begin
    FFieldEvents[vInt].Field.OnChange := FFieldEvents[vInt].OnChange;
    FFieldEvents[vInt].Field.OnValidate := FFieldEvents[vInt].OnValidate;
    FFieldEvents[vInt].Field.ReadOnly := FFieldEvents[vInt].ReadOnly;
  end;
  SetLength(FFieldEvents, 0);
end;

{ TRALMigRDWFormLoader }

type
  { Fills the fields of the form from another dataset, each value in the type of the
    field: RDW took the types of the form, whatever the column was }
  TRALMigRDWFormLoader = class(TRALStorage)
  private
    FSource: TDataSet;
  public
    procedure LoadFromStream(ADataset: TDataSet; AStream: TStream); override;
    procedure SaveToStream(ADataset: TDataSet; AStream: TStream); override;
  end;

  TRALMigRDWFormLoaderLink = class(TRALStorageLink)
  private
    FSource: TDataSet;
  public
    function GetStorage: TRALStorage; override;
  end;

function TRALMigRDWFormLoaderLink.GetStorage: TRALStorage;
begin
  Result := TRALMigRDWFormLoader.Create;
  TRALMigRDWFormLoader(Result).FSource := FSource;
end;

function IsText(AField: TField): Boolean;
begin
  Result := AField.DataType in [ftString, ftFixedChar, ftWideString, ftFixedWideChar, ftMemo,
    ftFmtMemo, ftWideMemo];
end;

type
  /// Fills a dataset from the text of a JSON.
  TRALMigRDWJsonLoader = class(TRALStorage)
  private
    FJson: string;
  public
    procedure LoadFromStream(ADataset: TDataSet; AStream: TStream); override;
    procedure SaveToStream(ADataset: TDataSet; AStream: TStream); override;
  end;

  TRALMigRDWJsonLoaderLink = class(TRALStorageLink)
  private
    FJson: string;
  public
    function GetStorage: TRALStorage; override;
  end;

function TRALMigRDWJsonLoaderLink.GetStorage: TRALStorage;
begin
  Result := TRALMigRDWJsonLoader.Create;
  TRALMigRDWJsonLoader(Result).FJson := FJson;
end;

procedure TRALMigRDWJsonLoader.LoadFromStream(ADataset: TDataSet; AStream: TStream);
var
  vDef: TFieldDef;
  vField: TField;
  vJson: TRALJSON;
  vNames: TStringList;
  vObject: TRALJSONObject;
  vRow, vRows, vInt, vPos: Integer;
  vText: string;

  function RowOf(AIndex: Integer): TRALJSONObject;
  begin
    Result := nil;
    if vJson is TRALJSONObject then
      Result := TRALJSONObject(vJson)
    else if vJson.AsArray.Get(AIndex) is TRALJSONObject then
      Result := TRALJSONObject(vJson.AsArray.Get(AIndex));
  end;

  function TextOf(AValue: TRALJSON): string;
  begin
    if (AValue is TRALJSONObject) or (AValue is TRALJSONArray) then
      Result := string(AValue.ToJSON)
    else
      Result := string(AValue.AsString);
  end;

begin
  if ADataset.Active then
    ADataset.Close;
  vJson := TRALJSON.ParseJSON(StringRAL(FJson));
  vNames := TStringList.Create;
  try
    vRows := 1;
    if vJson is TRALJSONArray then
      vRows := vJson.AsArray.Count
    else if not (vJson is TRALJSONObject) then
      raise Exception.Create('OpenJson: the text is not a JSON array nor an object');
    // the size of each text field: the longest value
    for vRow := 0 to vRows - 1 do
    begin
      vObject := RowOf(vRow);
      if vObject = nil then
        Continue;
      for vInt := 0 to vObject.Count - 1 do
      begin
        vPos := vNames.IndexOf(string(vObject.Names[vInt]));
        if vPos < 0 then
          vPos := vNames.Add(string(vObject.Names[vInt]));
        vText := TextOf(vObject.Get(vInt));
        if Length(vText) > Integer({$IFDEF FPC}PtrInt{$ELSE}NativeInt{$ENDIF}(vNames.Objects[vPos])) then
          vNames.Objects[vPos] := TObject({$IFDEF FPC}PtrInt{$ELSE}NativeInt{$ENDIF}(Length(vText)));
      end;
    end;
    if ADataset.Fields.Count = 0 then
    begin
      ADataset.FieldDefs.Clear;
      for vInt := 0 to vNames.Count - 1 do
      begin
        vDef := ADataset.FieldDefs.AddFieldDef;
        vDef.Name := vNames[vInt];
        vPos := Integer({$IFDEF FPC}PtrInt{$ELSE}NativeInt{$ENDIF}(vNames.Objects[vInt]));
        if vPos > 4000 then
          vDef.DataType := ftMemo
        else
        begin
          vDef.DataType := ftString;
          vDef.Size := vPos + 1;
        end;
      end;
    end
    else
      for vInt := 0 to ADataset.Fields.Count - 1 do
        ADataset.Fields[vInt].Required := False;
    RALStorageOpen(ADataset);
    for vRow := 0 to vRows - 1 do
    begin
      vObject := RowOf(vRow);
      if vObject = nil then
        Continue;
      ADataset.Append;
      for vInt := 0 to vObject.Count - 1 do
      begin
        vField := ADataset.FindField(string(vObject.Names[vInt]));
        if (vField <> nil) and (vField.FieldKind = fkData) and not vObject.Get(vInt).IsNull then
          if IsText(vField) or not (vField is TNumericField) then
            vField.AsString := TextOf(vObject.Get(vInt))
          else
            vField.AsFloat := vObject.Get(vInt).AsNumber;
      end;
      ADataset.Post;
      RALStoragePosted(ADataset);
    end;
  finally
    vNames.Free;
    vJson.Free;
  end;
end;

procedure TRALMigRDWJsonLoader.SaveToStream(ADataset: TDataSet; AStream: TStream);
begin
  raise Exception.Create('RALMigRDWClient: this storage only loads');
end;


procedure CopyValue(AFrom, ATo: TField);
var
  vStream: TMemoryStream;
begin
  if AFrom.IsNull then
    Exit;
  if IsText(ATo) then
    ATo.AsString := AFrom.AsString
  else if (ATo is TBlobField) and (AFrom is TBlobField) then
  begin
    vStream := TMemoryStream.Create;
    try
      TBlobField(AFrom).SaveToStream(vStream);
      vStream.Position := 0;
      TBlobField(ATo).LoadFromStream(vStream);
    finally
      FreeAndNil(vStream);
    end;
  end
  else if ATo is TBooleanField then
  begin
    if AFrom is TBooleanField then
      ATo.AsBoolean := AFrom.AsBoolean
    else if IsText(AFrom) then
      ATo.AsBoolean := (AFrom.AsString <> '') and
        (Pos(UpperCase(Copy(AFrom.AsString, 1, 1)), 'TSY1') > 0)
    else
      ATo.AsBoolean := AFrom.AsFloat <> 0;
  end
  else if (AFrom is TBooleanField) and (ATo is TNumericField) then
    ATo.AsInteger := Ord(AFrom.AsBoolean)
  else if ATo.DataType in [ftDate, ftTime, ftDateTime, ftTimeStamp] then
    ATo.AsDateTime := AFrom.AsDateTime
  else if ATo.DataType in [ftFloat, ftCurrency] then
    ATo.AsFloat := AFrom.AsFloat
  else
    ATo.Value := AFrom.Value;
end;

procedure TRALMigRDWFormLoader.LoadFromStream(ADataset: TDataSet; AStream: TStream);
var
  vInt: Integer;
  vField, vFrom: TField;
  vDef: TFieldDef;
  vTo: array of TField;
begin
  if ADataset.Active then
    ADataset.Close;
  ADataset.FieldDefs.Clear;
  for vInt := 0 to ADataset.Fields.Count - 1 do
  begin
    vField := ADataset.Fields[vInt];
    if vField.FieldKind <> fkData then
      Continue;
    vFrom := FSource.FindField(vField.FieldName);
    if (vField is TStringField) and (vFrom is TStringField) and (vFrom.Size > vField.Size) then
      vField.Size := vFrom.Size;
    vField.Required := False;
    vDef := ADataset.FieldDefs.AddFieldDef;
    vDef.Name := vField.FieldName;
    // the values are the ones of the server
    if vField.DataType = ftAutoInc then
      vDef.DataType := ftInteger
    else
      vDef.DataType := vField.DataType;
    if vField.DataType in [ftString, ftFixedChar, ftWideString, ftFixedWideChar, ftBCD, ftFMTBcd,
      ftBytes, ftVarBytes] then
      vDef.Size := vField.Size;
    if vField is TFMTBCDField then
      vDef.Precision := TFMTBCDField(vField).Precision
    else if vField is TBCDField then
      vDef.Precision := TBCDField(vField).Precision;
  end;
  RALStorageOpen(ADataset);

  SetLength(vTo, FSource.Fields.Count);
  for vInt := 0 to High(vTo) do
  begin
    vTo[vInt] := ADataset.FindField(FSource.Fields[vInt].FieldName);
    if (vTo[vInt] <> nil) and (vTo[vInt].FieldKind <> fkData) then
      vTo[vInt] := nil;
  end;
  FSource.First;
  while not FSource.Eof do
  begin
    ADataset.Append;
    for vInt := 0 to High(vTo) do
      if vTo[vInt] <> nil then
        CopyValue(FSource.Fields[vInt], vTo[vInt]);
    ADataset.Post;
    RALStoragePosted(ADataset);
    FSource.Next;
  end;
end;

procedure TRALMigRDWFormLoader.SaveToStream(ADataset: TDataSet; AStream: TStream);
begin
  raise Exception.Create('RALMigRDWClient: this storage only loads');
end;

procedure TRALMigRDWState.CatchError(Sender: TObject; AException: StringRAL);
begin
  if FOpenError = '' then
    FOpenError := string(AException);
end;

{ TDWMassiveCache }

constructor TDWMassiveCache.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCommands := TRALDBSQLCache.Create;
  FDataSets := TList.Create;
end;

destructor TDWMassiveCache.Destroy;
var
  vInt: Integer;
begin
  for vInt := 0 to FDataSets.Count - 1 do
    TRALMigRDWDataSet(FDataSets[vInt]).RDWState.FMassiveCache := nil;
  FreeAndNil(FDataSets);
  FreeAndNil(FCommands);
  inherited Destroy;
end;

procedure TDWMassiveCache.Notification(AComponent: TComponent; AOperation: TOperation);
begin
  inherited Notification(AComponent, AOperation);
  if (AOperation = opRemove) and (FDataSets <> nil) then
    FDataSets.Remove(AComponent);
end;

procedure TDWMassiveCache.Clear;
var
  vInt: Integer;
begin
  FCommands.Clear;
  for vInt := 0 to FDataSets.Count - 1 do
    TRALMigRDWDataSet(FDataSets[vInt]).ClearMassive;
end;

{ a change that found no record is an error, as it was in RDW }
procedure TDWMassiveCache.CommandAnswers(ACache: TRALDBSQLCache; AFirst, ACount: IntegerRAL);
var
  vInt: Integer;
begin
  for vInt := AFirst to AFirst + ACount - 1 do
    if (FError = '') and (ACache.SQLList[vInt].Response.RowsAffected = 0) then
      FError := 'Record not found to update...';
end;

function TDWMassiveCache.MassiveCount: Integer;
var
  vInt: Integer;
begin
  Result := FCommands.Count;
  for vInt := 0 to FDataSets.Count - 1 do
    Inc(Result, TRALMigRDWDataSet(FDataSets[vInt]).MassiveCount);
end;

{ TRALMigRDWConnectionHelper }

function TRALMigRDWConnectionHelper.RDWState: TRALMigRDWState;
begin
  Result := StateOf(Self);
end;

function TRALMigRDWConnectionHelper.RDWClient: TRALClient;
begin
  if Client = nil then
  begin
    Client := TRALClient.Create(Self);
    Client.BaseURL.Text := 'http://127.0.0.1:8082';
  end;
  // RDW spoke through Indy
  if Client.EngineType = '' then
    Client.EngineType := 'Indy';
  Result := Client;
end;

function TRALMigRDWConnectionHelper.RDWLogin: TRALClientBasicAuth;
var
  vClient: TRALClient;
begin
  vClient := RDWClient;
  if not (vClient.Authentication is TRALClientBasicAuth) then
    vClient.Authentication := TRALClientBasicAuth.Create(Self);
  Result := TRALClientBasicAuth(vClient.Authentication);
end;

function TRALMigRDWConnectionHelper.GetLogin: string;
begin
  Result := string(RDWLogin.UserName);
end;

procedure TRALMigRDWConnectionHelper.SetLogin(const AValue: string);
begin
  RDWLogin.UserName := StringRAL(AValue);
end;

function TRALMigRDWConnectionHelper.GetPassword: string;
begin
  Result := string(RDWLogin.Password);
end;

procedure TRALMigRDWConnectionHelper.SetPassword(const AValue: string);
begin
  RDWLogin.Password := StringRAL(AValue);
end;

function TRALMigRDWConnectionHelper.RDWStorage: TRALStorageLink;
var
  vState: TRALMigRDWState;
begin
  vState := RDWState;
  if vState.FStorage = nil then
    vState.FStorage := TRALStorageBINLink.Create(vState);
  Result := vState.FStorage;
end;

procedure TRALMigRDWConnectionHelper.SetAddress(const AHost: string; APort: Integer; ASSL: Boolean);
begin
  if ASSL then
    RDWClient.BaseURL.Text := 'https://' + AHost + ':' + IntToStr(APort)
  else
    RDWClient.BaseURL.Text := 'http://' + AHost + ':' + IntToStr(APort);
end;

function TRALMigRDWConnectionHelper.GetPoolerService: string;
var
  vPort: Integer;
  vSSL: Boolean;
begin
  SplitURL(RDWClient.BaseURL.Text, Result, vPort, vSSL);
end;

procedure TRALMigRDWConnectionHelper.SetPoolerService(const AValue: string);
var
  vHost: string;
  vPort: Integer;
  vSSL: Boolean;
begin
  SplitURL(RDWClient.BaseURL.Text, vHost, vPort, vSSL);
  SetAddress(Trim(AValue), vPort, vSSL);
end;

function TRALMigRDWConnectionHelper.GetPoolerPort: Integer;
var
  vHost: string;
  vSSL: Boolean;
begin
  SplitURL(RDWClient.BaseURL.Text, vHost, Result, vSSL);
end;

procedure TRALMigRDWConnectionHelper.SetPoolerPort(AValue: Integer);
var
  vHost: string;
  vPort: Integer;
  vSSL: Boolean;
begin
  SplitURL(RDWClient.BaseURL.Text, vHost, vPort, vSSL);
  SetAddress(vHost, AValue, vSSL);
end;

function TRALMigRDWConnectionHelper.GetTypeRequest: TTypeRequest;
var
  vHost: string;
  vPort: Integer;
  vSSL: Boolean;
begin
  SplitURL(RDWClient.BaseURL.Text, vHost, vPort, vSSL);
  if vSSL then
    Result := trHttps
  else
    Result := trHttp;
end;

procedure TRALMigRDWConnectionHelper.SetTypeRequest(AValue: TTypeRequest);
var
  vHost: string;
  vPort: Integer;
  vSSL: Boolean;
begin
  SplitURL(RDWClient.BaseURL.Text, vHost, vPort, vSSL);
  SetAddress(vHost, vPort, AValue = trHttps);
end;

function TRALMigRDWConnectionHelper.GetConnectTimeOut: Integer;
begin
  Result := RDWClient.ConnectTimeout;
end;

procedure TRALMigRDWConnectionHelper.SetConnectTimeOut(AValue: Integer);
begin
  RDWClient.ConnectTimeout := AValue;
end;

function TRALMigRDWConnectionHelper.GetRequestTimeOut: Integer;
begin
  Result := RDWClient.RequestTimeout;
end;

procedure TRALMigRDWConnectionHelper.SetRequestTimeOut(AValue: Integer);
begin
  RDWClient.RequestTimeout := AValue;
end;

{ the route of the pooler: [/DataRoute][/ServerContext]/Class.Pooler }
procedure FixModuleRoute(AConnection: TRALDBConnection; AState: TRALMigRDWState);

  function Part(AText: string): string;
  begin
    Result := '';
    while (AText <> '') and (AText[1] = '/') do
      Delete(AText, 1, 1);
    while (AText <> '') and (AText[Length(AText)] = '/') do
      Delete(AText, Length(AText), 1);
    if AText <> '' then
      Result := '/' + AText;
  end;

begin
  AConnection.ModuleRoute := StringRAL(Part(AState.FDataRoute) + Part(AState.FContext) +
    Part(AState.FPooler));
end;

function TRALMigRDWConnectionHelper.GetPoolerName: string;
var
  vPos: Integer;
begin
  Result := RDWState.FPooler;
  if Result <> '' then
    Exit;
  Result := string(ModuleRoute);
  vPos := LastDelimiter('/', Result);
  Delete(Result, 1, vPos);
end;

procedure TRALMigRDWConnectionHelper.SetPoolerName(const AValue: string);
begin
  RDWState.FPooler := Trim(AValue);
  FixModuleRoute(Self, RDWState);
end;

function TRALMigRDWConnectionHelper.GetDataRoute: string;
begin
  Result := RDWState.FDataRoute;
end;

procedure TRALMigRDWConnectionHelper.SetDataRoute(const AValue: string);
begin
  RDWState.FPooler := PoolerName;
  RDWState.FDataRoute := Trim(AValue);
  FixModuleRoute(Self, RDWState);
end;

function TRALMigRDWConnectionHelper.GetServerContext: string;
begin
  Result := RDWState.FContext;
end;

procedure TRALMigRDWConnectionHelper.SetServerContext(const AValue: string);
begin
  RDWState.FPooler := PoolerName;
  RDWState.FContext := Trim(AValue);
  FixModuleRoute(Self, RDWState);
end;

function TRALMigRDWConnectionHelper.GetOnBeforeConnect: TRALMigRDWBeforeConnect;
begin
  Result := RDWState.FOnBeforeConnect;
end;

procedure TRALMigRDWConnectionHelper.SetOnBeforeConnect(const AValue: TRALMigRDWBeforeConnect);
begin
  RDWState.FOnBeforeConnect := AValue;
end;

function TRALMigRDWConnectionHelper.GetOnConnection: TRALMigRDWResult;
begin
  Result := RDWState.FOnConnection;
end;

procedure TRALMigRDWConnectionHelper.SetOnConnection(const AValue: TRALMigRDWResult);
begin
  RDWState.FOnConnection := AValue;
end;

function TRALMigRDWConnectionHelper.GetActive: Boolean;
begin
  Result := RDWState.FActive;
end;

procedure TRALMigRDWConnectionHelper.SetActive(AValue: Boolean);
var
  vState: TRALMigRDWState;
  vResponse: TRALResponse;
  vError: string;
begin
  vState := RDWState;
  if not AValue then
  begin
    vState.FActive := False;
    Exit;
  end;
  // the handler of OnBeforeConnect may use the connection
  if vState.FActive or vState.FConnecting then
    Exit;
  vState.FConnecting := True;
  try
    if Assigned(vState.FOnBeforeConnect) then
      vState.FOnBeforeConnect(Self);
    vError := '';
    vResponse := nil;
    try
      try
        RDWClient.Request.Clear;
        RDWClient.Get(ModuleRoute + '/echopooler', vResponse);
        // a TRALDBModule that is not of a migrated server has no echo
        if (vResponse.TransportError = rteNone) and (vResponse.StatusCode = 404) then
        begin
          FreeAndNil(vResponse);
          RDWClient.Request.Clear;
          RDWClient.Get(ModuleRoute + '/gettables', vResponse);
        end;
        vError := ResponseError(vResponse);
      except
        on e: Exception do
          vError := e.Message;
      end;
    finally
      FreeAndNil(vResponse);
    end;
    vState.FActive := vError = '';
    vState.FConnectError := vError;
  finally
    vState.FConnecting := False;
  end;
  if vError = '' then
    Exit;
  // only a failure is told here: the success is told by each command
  if Assigned(vState.FOnConnection) then
    vState.FOnConnection(False, vError)
  else
    raise Exception.Create(vError);
end;

procedure TRALMigRDWConnectionHelper.Close;
begin
  Active := False;
end;

procedure TRALMigRDWConnectionHelper.Open;
begin
  Active := True;
end;

procedure TRALMigRDWConnectionHelper.ApplyUpdates(const ADataSets: array of TObject;
  var AError: Boolean; var AMessage: string);
var
  vInt: Integer;
begin
  AError := False;
  AMessage := '';
  try
    Active := True;
    StartTransaction;
    try
      for vInt := Low(ADataSets) to High(ADataSets) do
        TRALMigRDWDataSet(ADataSets[vInt]).ApplyUpdates;
    except
      Rollback;
      raise;
    end;
    // sends them and hands the answers back to the datasets
    for vInt := Low(ADataSets) to High(ADataSets) do
      TRALMigRDWDataSet(ADataSets[vInt]).RDWState.Watch;
    try
      Commit;
    finally
      for vInt := Low(ADataSets) to High(ADataSets) do
        TRALMigRDWDataSet(ADataSets[vInt]).RDWState.Unwatch;
    end;
    for vInt := Low(ADataSets) to High(ADataSets) do
      TRALMigRDWDataSet(ADataSets[vInt]).RDWState.RaiseWatched;
    for vInt := Low(ADataSets) to High(ADataSets) do
      if TRALMigRDWDataSet(ADataSets[vInt]).CanRefresh then
        TRALMigRDWDataSet(ADataSets[vInt]).Refresh;
  except
    on e: Exception do
    begin
      AError := True;
      AMessage := e.Message;
    end;
  end;
end;

procedure TRALMigRDWConnectionHelper.ApplyUpdates(ACache: TDWMassiveCache; var AError: Boolean;
  var AMessage: string);
var
  vInt: Integer;
  vState: TRALMigRDWState;
begin
  AError := False;
  AMessage := '';
  if ACache.MassiveCount = 0 then
    Exit;
  ACache.FError := '';
  try
    try
      Active := True;
      if not Active then
        raise Exception.Create(RDWState.FConnectError);
      StartTransaction;
      try
        // what ExecSQL kept (MassiveType = mtMassiveObject) goes before the changes
        for vInt := 0 to ACache.FDataSets.Count - 1 do
        begin
          vState := TRALMigRDWDataSet(ACache.FDataSets[vInt]).RDWState;
          if (vState.FCommands <> nil) and (vState.FCommands.Count > 0) then
            Enqueue(vState.FCommands, vState.CommandAnswers);
        end;
        Enqueue(ACache.FCommands, ACache.CommandAnswers);
      except
        Rollback;
        raise;
      end;
      Commit;
      if ACache.FError <> '' then
        raise Exception.Create(ACache.FError);
    finally
      ACache.Clear;
    end;
  except
    on e: Exception do
    begin
      AError := True;
      AMessage := e.Message;
      Exit;
    end;
  end;
  // RDW told nothing of these: the values came in the answer of the changes
  Inc(RDWState.FQuiet);
  try
    for vInt := 0 to ACache.FDataSets.Count - 1 do
      if TRALMigRDWDataSet(ACache.FDataSets[vInt]).Active and
         (ACache.ReflectChanges or TRALMigRDWDataSet(ACache.FDataSets[vInt]).ReflectChanges) then
        TRALMigRDWDataSet(ACache.FDataSets[vInt]).Refresh;
  finally
    Dec(RDWState.FQuiet);
  end;
end;

procedure TRALMigRDWConnectionHelper.ApplyUpdates(ACache: TDWMassiveCache);
var
  vError: Boolean;
  vMessage: string;
begin
  ApplyUpdates(ACache, vError, vMessage);
  if vError then
    raise Exception.Create(vMessage);
end;

procedure TRALMigRDWConnectionHelper.OpenDatasets(const ADataSets: array of TObject);
var
  vInt: Integer;
begin
  Active := True;
  for vInt := Low(ADataSets) to High(ADataSets) do
  begin
    TRALMigRDWDataSet(ADataSets[vInt]).Close;
    TRALMigRDWDataSet(ADataSets[vInt]).Open;
  end;
end;

procedure TRALMigRDWConnectionHelper.OpenDatasets(const ADataSets: array of TObject;
  var AError: Boolean; var AMessage: string; ABinary: Boolean);
begin
  AError := False;
  AMessage := '';
  try
    OpenDatasets(ADataSets);
  except
    on e: Exception do
    begin
      AError := True;
      AMessage := e.Message;
    end;
  end;
end;

function TRALMigRDWConnectionHelper.GetTableNames(var ANames: TStringList): Boolean;
var
  vTables: TRALDBInfoTables;
  vInt: Integer;
begin
  if ANames = nil then
    ANames := TStringList.Create;
  ANames.Clear;
  Active := True;
  vTables := GetTables;
  try
    Result := vTables <> nil;
    if Result then
      for vInt := 0 to vTables.Count - 1 do
        if not vTables.Table[vInt].IsSystem then
          ANames.Add(string(vTables.Table[vInt].Name));
  finally
    FreeAndNil(vTables);
  end;
end;

{ the names of the fields of a table, or only those of its key }
function FieldNames(AConnection: TRALDBConnection; const ATable: string; ANames: TStringList;
  AKeys: Boolean): Boolean;
const
  cInKey = 8;  // TRALDB.GetFieldProviderFlags
var
  vFields: TRALDBInfoFields;
  vInt: Integer;
begin
  ANames.Clear;
  AConnection.Active := True;
  vFields := AConnection.InfoFieldsFromSQL(StringRAL('select * from ' + ATable));
  try
    Result := vFields <> nil;
    if Result then
      for vInt := 0 to vFields.Count - 1 do
        if (not AKeys) or ((vFields.Field[vInt].Flags and cInKey) > 0) then
          ANames.Add(string(vFields.Field[vInt].FieldName));
  finally
    FreeAndNil(vFields);
  end;
end;

function TRALMigRDWConnectionHelper.GetFieldNames(ATable: string; var ANames: TStringList): Boolean;
begin
  if ANames = nil then
    ANames := TStringList.Create;
  Result := FieldNames(Self, ATable, ANames, False);
end;

function TRALMigRDWConnectionHelper.GetKeyFieldNames(ATable: string; var ANames: TStringList): Boolean;
begin
  if ANames = nil then
    ANames := TStringList.Create;
  Result := FieldNames(Self, ATable, ANames, True);
end;

{ TRALMigRDWDataSetHelper }

function TRALMigRDWDataSetHelper.RDWState: TRALMigRDWState;
begin
  Result := StateOf(Self);
end;

function TRALMigRDWDataSetHelper.Connect: Boolean;
begin
  if RALConnection = nil then
    raise Exception.Create('No database is set in DataBase');
  RALConnection.Active := True;
  Result := RALConnection.Active;
end;

procedure TRALMigRDWDataSetHelper.ConnectOrFail;
begin
  if not Connect then
    raise Exception.Create(RALConnection.RDWState.FConnectError);
end;

{ inside a transaction of the connection nothing went to the server yet }
function TRALMigRDWDataSetHelper.CanRefresh: Boolean;
begin
  Result := RDWState.FAutoRefresh and Active and not RALConnection.InTransaction;
end;

{ tells OnGetDataError; True when the error is to be raised }
function TRALMigRDWDataSetHelper.Failed(const AMessage: string): Boolean;
begin
  if Assigned(RDWState.FOnGetDataError) then
    RDWState.FOnGetDataError(False, AMessage);
  Result := RDWState.FRaiseErrors;
end;

function TRALMigRDWDataSetHelper.FailedWithError(const AMessage: string): Boolean;
begin
  Result := Failed(AMessage);
  if not RDWRaisesWithError then
    Result := False;
end;

{ all of it or nothing, as the pooler of RDW did: the changes go in one transaction }
procedure TRALMigRDWDataSetHelper.DoApply;
var
  vState: TRALMigRDWState;
  vOwn: Boolean;
begin
  vState := RDWState;
  if (vState.FLocal or (vState.FMassiveCache <> nil)) and ((vState.FCommands = nil) or (vState.FCommands.Count = 0)) then
  begin
    ClearMassive;
    Exit;
  end;
  ConnectOrFail;
  vOwn := (RALConnection <> nil) and not RALConnection.InTransaction;
  if vOwn then
  begin
    RALConnection.StartTransaction;
    vState.Watch;
  end;
  try
    try
      if (vState.FCommands <> nil) and (vState.FCommands.Count > 0) then
      begin
        RALConnection.Enqueue(vState.FCommands, vState.CommandAnswers);
        vState.FCommands.Clear;
      end;
      inherited ApplyUpdates;
    except
      if vOwn then
        RALConnection.Rollback;
      raise;
    end;
    vState.FPending := 0;
    if vOwn then
      RALConnection.Commit;
  except
    on e: Exception do
    begin
      if vOwn then
      begin
        vState.Unwatch;
        RALConnection.RDWState.Tell(e.Message, '');
      end;
      raise;
    end;
  end;
  if not vOwn then
    Exit;
  vState.Unwatch;
  RALConnection.RDWState.Tell(vState.FOpenError, 'ApplyUpdates Ok');
  vState.RaiseWatched;
end;

procedure TRALMigRDWDataSetHelper.DoExec;
var
  vState: TRALMigRDWState;
begin
  vState := RDWState;
  if vState.FMassiveType <> mtMassiveObject then
  begin
    ConnectOrFail;
    try
      inherited ExecSQL;
    except
      on e: Exception do
      begin
        RALConnection.RDWState.Tell(e.Message, '');
        raise;
      end;
    end;
    RALConnection.RDWState.Tell('', 'ExecuteCommand Ok');
    Exit;
  end;
  if vState.FCommands = nil then
    vState.FCommands := TRALDBSQLCache.Create;
  vState.FCommands.Add(StringRAL(SQL.Text), Params);
end;

procedure TRALMigRDWDataSetHelper.ApplyUpdates;
begin
  try
    DoApply;
  except
    on e: Exception do
      if Failed(e.Message) then
        raise;
  end;
  if CanRefresh then
    Refresh;
end;

function TRALMigRDWDataSetHelper.ApplyUpdates(var AError: string; AReleaseCache: Boolean): Boolean;
begin
  AError := '';
  Result := True;
  try
    DoApply;
  except
    on e: Exception do
    begin
      Result := False;
      AError := e.Message;
      if FailedWithError(e.Message) then
        raise;
    end;
  end;
  if Result and CanRefresh then
    Refresh;
end;

procedure TRALMigRDWDataSetHelper.ExecSQL;
begin
  try
    DoExec;
  except
    on e: Exception do
      if Failed(e.Message) then
        raise;
  end;
end;

function TRALMigRDWDataSetHelper.ExecSQL(var AError: string): Boolean;
begin
  AError := '';
  Result := True;
  try
    DoExec;
  except
    on e: Exception do
    begin
      Result := False;
      AError := e.Message;
      if FailedWithError(e.Message) then
        raise;
    end;
  end;
end;

procedure TRALMigRDWDataSetHelper.ExecProc;
var
  vError: string;
begin
  if not ExecProc(vError) and RaiseErrors then
    raise Exception.Create(vError);
end;

function TRALMigRDWDataSetHelper.ExecProc(var AError: string): Boolean;
begin
  AError := '';
  Result := True;
  try
    ConnectOrFail;
    try
      inherited ExecProc;
    except
      on e: Exception do
      begin
        RALConnection.RDWState.Tell(e.Message, '');
        raise;
      end;
    end;
    RALConnection.RDWState.Tell('', 'ExecuteCommand Ok');
  except
    on e: Exception do
    begin
      Result := False;
      AError := e.Message;
      if FailedWithError(e.Message) then
        raise;
    end;
  end;
end;

procedure TRALMigRDWDataSetHelper.ExecOrOpen;
begin
  if Pos('SELECT', UpperCase(Trim(SQL.Text))) = 1 then
    Open
  else
    ExecSQL;
end;

function TRALMigRDWDataSetHelper.InsertMySQLReturnID: Integer;
begin
  ExecSQL;
  Result := LastId;
end;

procedure TRALMigRDWDataSetHelper.Open;
begin
  Active := True;
end;

procedure TRALMigRDWDataSetHelper.Open(ASQL: string);
begin
  Active := False;
  SQL.Text := ASQL;
  Active := True;
end;

function TRALMigRDWDataSetHelper.ParamCount: Integer;
begin
  Result := Params.Count;
end;

procedure TRALMigRDWDataSetHelper.RefreshData;
begin
  Refresh;
end;

procedure TRALMigRDWDataSetHelper.ApplySort;
var
  vNames, vFields: string;
  vField: string;
  vPos: Integer;
begin
  if not (inherited Active) then
    Exit;
  vNames := '';
  vFields := RDWState.FSortFields + ';';
  repeat
    vPos := Pos(';', vFields);
    vField := Trim(Copy(vFields, 1, vPos - 1));
    vFields := Copy(vFields, vPos + 1, MaxInt);
    if vField = '' then
      Continue;
    if vNames <> '' then
      vNames := vNames + ';';
    vNames := vNames + vField;
    {$IFDEF FPC}
    // the bufdataset has no way to ignore the case here
    if SortOrder = soDesc then
      vNames := vNames + ' DESC';
    {$ELSE}
    if (SortOrder = soDesc) or (SortCaseSens = scNo) then
      vNames := vNames + ':';
    if SortOrder = soDesc then
      vNames := vNames + 'D';
    if SortCaseSens = scNo then
      vNames := vNames + 'N';
    {$ENDIF}
  until vFields = '';
  IndexFieldNames := vNames;
end;

function TRALMigRDWDataSetHelper.GetAutoSort: Boolean;
begin
  Result := RDWState.FAutoSort;
end;

function TRALMigRDWDataSetHelper.GetCacheUpdates: Boolean;
begin
  Result := not RDWState.FNoCache;
end;

function TRALMigRDWDataSetHelper.GetLastError: string;
begin
  Result := RDWState.FOpenError;
end;

function TRALMigRDWDataSetHelper.GetSortCaseSens: TRALMigRDWSortCaseSens;
begin
  Result := RDWState.FSortCaseSens;
end;

function TRALMigRDWDataSetHelper.GetSortFields: string;
begin
  Result := RDWState.FSortFields;
end;

function TRALMigRDWDataSetHelper.GetSortOrder: TRALMigRDWSortOrder;
begin
  Result := RDWState.FSortOrder;
end;

procedure TRALMigRDWDataSetHelper.SetAutoSort(AValue: Boolean);
begin
  RDWState.FAutoSort := AValue;
end;

procedure TRALMigRDWDataSetHelper.SetCacheUpdates(AValue: Boolean);
begin
  RDWState.FNoCache := not AValue;
end;

procedure TRALMigRDWDataSetHelper.SetSortCaseSens(AValue: TRALMigRDWSortCaseSens);
begin
  RDWState.FSortCaseSens := AValue;
  ApplySort;
end;

procedure TRALMigRDWDataSetHelper.SetSortFields(const AValue: string);
begin
  RDWState.FSortFields := AValue;
  ApplySort;
end;

procedure TRALMigRDWDataSetHelper.SetSortOrder(AValue: TRALMigRDWSortOrder);
begin
  RDWState.FSortOrder := AValue;
  ApplySort;
end;

procedure TRALMigRDWDataSetHelper.Refresh;
var
  vRecNo: Integer;
begin
  if not Active then
    Exit;
  if Assigned(BeforeRefresh) then
    BeforeRefresh(Self);
  vRecNo := 0;
  if RecordCount > 0 then
    vRecNo := RecNo;
  DisableControls;
  try
    // it does not close and open to the form
    RDWState.Mute;
    try
      Active := False;
      Active := True;
      if Active and (vRecNo > 1) and (RecordCount > 0) then
        MoveBy(vRecNo - 1);
    finally
      RDWState.Unmute;
    end;
  finally
    EnableControls;
  end;
  if Assigned(AfterRefresh) then
    AfterRefresh(Self);
  if Active and (not IsEmpty) and Assigned(AfterScroll) then
    AfterScroll(Self);
  // the details of an empty master are emptied too
  if RDWState.FMuted = 0 then
    RDWState.OpenDetails;
end;

function TRALMigRDWDataSetHelper.HasFormFields: Boolean;
var
  vInt: Integer;
begin
  Result := False;
  for vInt := 0 to Fields.Count - 1 do
    if (Fields[vInt].Owner <> TComponent(Self)) and (Fields[vInt].FieldKind = fkData) then
      Result := True;
end;

{ the rows come into a dataset with the fields of the server, and from it into the ones
  of the form }
procedure TRALMigRDWDataSetHelper.LoadIntoFormFields;
var
  vRows: TRALMigRDWDataSet;
  vLink: TRALMigRDWFormLoaderLink;
  vResponse: TRALDBSQLResponse;
  vStorage: TRALStorageLink;
  vFiltered: Boolean;
  vInt: Integer;
  vField: TField;
begin
  vLink := nil;
  vResponse := nil;
  vRows := TRALMigRDWDataSet(TComponentClass(ClassType).Create(nil));
  try
    vRows.RALConnection := RALConnection;
    vRows.Storage := Storage;
    vRows.OnError := RDWState.CatchError;
    vRows.SQL.Text := SQL.Text;
    vRows.Params.Assign(Params);
    TDataSet(vRows).Active := True;
    if RDWState.FOpenError <> '' then
      Exit;
    vLink := TRALMigRDWFormLoaderLink.Create(nil);
    vLink.FSource := vRows;
    vResponse := TRALDBSQLResponse.Create;
    // an answer needs something in it; the loader reads vRows instead
    vResponse.Stream.Size := 1;
    vStorage := Storage;
    vFiltered := Filtered;
    Storage := vLink;
    try
      Filtered := False;
      LoadProcResultSet(vResponse, 0);
      Filtered := vFiltered;
    finally
      Storage := vStorage;
    end;
    for vInt := 0 to vRows.Fields.Count - 1 do
      if pfInKey in vRows.Fields[vInt].ProviderFlags then
      begin
        vField := FindField(vRows.Fields[vInt].FieldName);
        if vField <> nil then
          vField.ProviderFlags := [pfInUpdate, pfInWhere, pfInKey];
      end;
  finally
    FreeAndNil(vResponse);
    FreeAndNil(vLink);
    FreeAndNil(vRows);
  end;
end;

procedure TRALMigRDWDataSetHelper.FindKeys;
const
  cInKey = 8;  // TRALDB.GetFieldProviderFlags
var
  vState: TRALMigRDWState;
  vFields: TRALDBInfoFields;
  vField: TField;
  vInt: Integer;
begin
  UpdateMode := upWhereAll;
  for vInt := 0 to Fields.Count - 1 do
    if pfInKey in Fields[vInt].ProviderFlags then
      UpdateMode := upWhereKeyOnly;
  if UpdateMode = upWhereKeyOnly then
    Exit;
  vState := RDWState;
  if (vState.FKeys = nil) or (vState.FKeysSQL <> SQL.Text) then
  begin
    if vState.FKeys = nil then
      vState.FKeys := TStringList.Create;
    vState.FKeys.Clear;
    vState.FKeysSQL := SQL.Text;
    vFields := nil;
    try
      try
        vFields := RALConnection.InfoFieldsFromSQL(StringRAL(SQL.Text));
        if vFields <> nil then
          for vInt := 0 to vFields.Count - 1 do
            if (vFields.Field[vInt].Flags and cInKey) > 0 then
              vState.FKeys.Add(string(vFields.Field[vInt].FieldName));
      except
        // without the key every column is compared
        vState.FKeys.Clear;
      end;
    finally
      FreeAndNil(vFields);
    end;
  end;
  for vInt := 0 to vState.FKeys.Count - 1 do
  begin
    vField := FindField(vState.FKeys[vInt]);
    if vField <> nil then
    begin
      vField.ProviderFlags := [pfInUpdate, pfInWhere, pfInKey];
      UpdateMode := upWhereKeyOnly;
    end;
  end;
end;

procedure TRALMigRDWDataSetHelper.OpenJson(const AJson: string);
var
  vLink: TRALMigRDWJsonLoaderLink;
  vResponse: TRALDBSQLResponse;
  vStorage: TRALStorageLink;
  vFiltered: Boolean;
begin
  if Active then
    Close;
  // the rows are of nobody's table
  if UpdateTableName = '' then
    SetLocal(True);
  vStorage := Storage;
  vFiltered := Filtered;
  vResponse := nil;
  vLink := TRALMigRDWJsonLoaderLink.Create(nil);
  try
    vLink.FJson := AJson;
    vResponse := TRALDBSQLResponse.Create;
    // an answer needs something in it; the loader reads the text instead
    vResponse.Stream.Size := 1;
    Storage := vLink;
    Filtered := False;
    LoadProcResultSet(vResponse, 0);
    Filtered := vFiltered;
    First;
  finally
    Storage := vStorage;
    vResponse.Free;
    vLink.Free;
  end;
end;

{ RAL refuses a Post with no table to write to: a comment is a statement that the
  dataset keeps and DoApply gives up }
procedure TRALMigRDWDataSetHelper.SetLocal(AValue: Boolean);
const
  cNothing = '-- UpdateTableName is empty';

  procedure Change(ASQL: TStrings);
  begin
    if AValue and (Trim(ASQL.Text) = '') then
      ASQL.Text := cNothing
    else if (not AValue) and (Trim(ASQL.Text) = cNothing) then
      ASQL.Clear;
  end;

begin
  if RDWState.FLocal = AValue then
    Exit;
  RDWState.FLocal := AValue;
  Change(UpdateSQL.InsertSQL);
  Change(UpdateSQL.UpdateSQL);
  Change(UpdateSQL.DeleteSQL);
end;

function TRALMigRDWDataSetHelper.GetIsActive: Boolean;
begin
  Result := inherited Active;
end;

{ an open that failed is only told to OnError in RAL; RDW raises it }
procedure TRALMigRDWDataSetHelper.SetIsActive(AValue: Boolean);
var
  vState: TRALMigRDWState;
  {$IFDEF FPC}
  vInt: Integer;
  {$ENDIF}
begin
  if not AValue then
  begin
    inherited Active := False;
    Exit;
  end;
  if inherited Active then
    Exit;
  // before the request: it is where the params are set. A Refresh has it quiet
  if Assigned(BeforeOpen) then
    BeforeOpen(Self);
  try
    if not Connect then
      Exit;
    vState := RDWState;
    vState.Hook;
    vState.TakeFromMaster;
    vState.FPending := 0;
    SetLocal((Trim(UpdateTableName) = '') and (vState.FLocal or
      (Trim(UpdateSQL.InsertSQL.Text + UpdateSQL.UpdateSQL.Text + UpdateSQL.DeleteSQL.Text) = '')));
    vState.Watch;
    vState.Mute;
    try
      if (StoredProcName = '') and HasFormFields then
        LoadIntoFormFields
      else
        inherited Active := True;
    except
      on e: Exception do
        if vState.FOpenError = '' then
          vState.FOpenError := e.Message;
    end;
    vState.Unmute;
    vState.Unwatch;
    RALConnection.RDWState.Tell(vState.FOpenError, 'ExecuteCommand Ok');
    vState.RaiseWatched;
    // the database checks what is required, as in RDW: it may fill the key itself
    {$IFDEF FPC}
    for vInt := 0 to Fields.Count - 1 do
      Fields[vInt].Required := False;
    {$ELSE}
    UpdateOptions.CheckRequired := False;
    {$ENDIF}
    if vState.FLocal then
      UpdateTable := ''
    else
      FindKeys;
  except
    // with the event nothing is raised here; without it RDW raised whatever RaiseErrors
    // says, and RESTDW2RAL followed it
    on e: Exception do
      if Assigned(RDWState.FOnGetDataError) then
        Failed(e.Message)
      else if RaiseErrors or RDWRaisesWithError then
        raise;
  end;
  if not inherited Active then
    Exit;
  if RDWState.FAutoSort and (RDWState.FSortFields <> '') then
  begin
    ApplySort;
    First;
  end;
  if Assigned(AfterOpen) then
    AfterOpen(Self);
  if Active and (not IsEmpty) and Assigned(AfterScroll) then
    AfterScroll(Self);
  // the details of an empty master are emptied too
  if RDWState.FMuted = 0 then
    RDWState.OpenDetails;
end;

function TRALMigRDWDataSetHelper.GetMassiveCache: TDWMassiveCache;
begin
  Result := RDWState.FMassiveCache;
end;

procedure TRALMigRDWDataSetHelper.SetMassiveCache(AValue: TDWMassiveCache);
var
  vState: TRALMigRDWState;
begin
  vState := RDWState;
  if vState.FMassiveCache = AValue then
    Exit;
  if vState.FMassiveCache <> nil then
    vState.FMassiveCache.FDataSets.Remove(Self);
  vState.FMassiveCache := AValue;
  if AValue = nil then
    Exit;
  AValue.FDataSets.Add(Self);
  Self.FreeNotification(AValue);
  vState.Hook;
end;

function TRALMigRDWDataSetHelper.GetMassiveType: TMassiveType;
begin
  Result := RDWState.FMassiveType;
end;

procedure TRALMigRDWDataSetHelper.SetMassiveType(AValue: TMassiveType);
begin
  RDWState.FMassiveType := AValue;
end;

function TRALMigRDWDataSetHelper.MassiveCount: Integer;
begin
  Result := 0;
  if not RDWState.FLocal then
    Result := RDWState.FPending;
  if RDWState.FCommands <> nil then
    Inc(Result, RDWState.FCommands.Count);
end;

procedure TRALMigRDWDataSetHelper.ClearMassive;
begin
  RDWState.FPending := 0;
  FreeAndNil(RDWState.FCommands);
  if (RALConnection = nil) or RALConnection.InTransaction then
    Exit;
  // the queue of the changes leaves the dataset with the transaction, which is not sent
  RALConnection.StartTransaction;
  try
    inherited ApplyUpdates;
  finally
    RALConnection.Rollback;
  end;
end;

function TRALMigRDWDataSetHelper.GetAutoCommitData: Boolean;
begin
  Result := RDWState.FAutoCommit;
end;

procedure TRALMigRDWDataSetHelper.SetAutoCommitData(AValue: Boolean);
begin
  RDWState.FAutoCommit := AValue;
  if AValue then
    RDWState.Hook;
end;

function TRALMigRDWDataSetHelper.GetAutoRefresh: Boolean;
begin
  Result := RDWState.FAutoRefresh;
end;

procedure TRALMigRDWDataSetHelper.SetAutoRefresh(AValue: Boolean);
begin
  RDWState.FAutoRefresh := AValue;
end;

function TRALMigRDWDataSetHelper.GetDataBase: TRALDBConnection;
begin
  Result := RALConnection;
end;

procedure TRALMigRDWDataSetHelper.SetDataBase(AValue: TRALDBConnection);
begin
  RALConnection := AValue;
  if (AValue <> nil) and (Storage = nil) then
    Storage := AValue.RDWStorage;
end;

function TRALMigRDWDataSetHelper.GetOnGetDataError: TRALMigRDWResult;
begin
  Result := RDWState.FOnGetDataError;
end;

procedure TRALMigRDWDataSetHelper.SetOnGetDataError(const AValue: TRALMigRDWResult);
begin
  RDWState.FOnGetDataError := AValue;
end;

function TRALMigRDWDataSetHelper.GetMasterCascade: Boolean;
begin
  Result := RDWState.FCascade;
end;

procedure TRALMigRDWDataSetHelper.SetMasterCascade(AValue: Boolean);
begin
  RDWState.FCascade := AValue;
end;

function TRALMigRDWDataSetHelper.GetMasterDataSet: TRALMigRDWDataSet;
begin
  Result := nil;
  if RDWState.FMaster <> nil then
    Result := TRALMigRDWDataSet(RDWState.FMaster.Owner);
end;

function TRALMigRDWDataSetHelper.GetMasterFields: string;
begin
  Result := RDWState.FMasterFields;
end;

procedure TRALMigRDWDataSetHelper.SetMasterFields(const AValue: string);
begin
  RDWState.FMasterFields := AValue;
end;

procedure TRALMigRDWDataSetHelper.SetMasterDataSet(AValue: TRALMigRDWDataSet);
begin
  if (AValue = nil) or (TObject(AValue) = TObject(Self)) then
    RDWState.SetMaster(nil)
  else
    RDWState.SetMaster(AValue.RDWState);
end;

function TRALMigRDWDataSetHelper.GetRelationFields: TStringList;
begin
  if RDWState.FRelation = nil then
    RDWState.FRelation := TStringList.Create;
  Result := RDWState.FRelation;
end;

procedure TRALMigRDWDataSetHelper.SetRelationFields(AValue: TStringList);
begin
  RelationFields.Assign(AValue);
end;

function TRALMigRDWDataSetHelper.GetSequenceField: string;
begin
  Result := RDWState.FSequenceField;
end;

procedure TRALMigRDWDataSetHelper.SetSequenceField(const AValue: string);
begin
  RDWState.FSequenceField := AValue;
end;

function TRALMigRDWDataSetHelper.GetSequenceName: string;
begin
  Result := RDWState.FSequenceName;
end;

procedure TRALMigRDWDataSetHelper.SetSequenceName(const AValue: string);
begin
  RDWState.FSequenceName := AValue;
end;

function TRALMigRDWDataSetHelper.NextOfSequence(out AValue: Int64): Boolean;
const
  CForms: array[0..1] of string = ('select gen_id(%s, 1) as genid from rdb$database',
    'select nextval(''%s'') as genid');
var
  vInt: Integer;

  function Ask(const AForm: string): Boolean;
  var
    vRows: TRALMigRDWDataSet;
  begin
    vRows := TRALMigRDWDataSet(TComponentClass(ClassType).Create(nil));
    Inc(RALConnection.RDWState.FQuiet);
    try
      vRows.DataBase := RALConnection;
      vRows.SQL.Text := Format(AForm, [SequenceName]);
      vRows.RaiseErrors := False;
      vRows.Active := True;
      Result := vRows.Active and not vRows.IsEmpty;
      if Result then
        AValue := StrToInt64Def(vRows.Fields[0].AsString, 0);
    finally
      Dec(RALConnection.RDWState.FQuiet);
      FreeAndNil(vRows);
    end;
  end;

begin
  AValue := 0;
  Result := False;
  if RDWState.FSequenceSQL <> '' then
  begin
    Result := Ask(RDWState.FSequenceSQL);
    Exit;
  end;
  for vInt := Low(CForms) to High(CForms) do
  begin
    Result := Ask(CForms[vInt]);
    if Result then
    begin
      RDWState.FSequenceSQL := CForms[vInt];
      Exit;
    end;
  end;
end;

function TRALMigRDWDataSetHelper.GetRaiseErrors: Boolean;
begin
  Result := RDWState.FRaiseErrors;
end;

procedure TRALMigRDWDataSetHelper.SetRaiseErrors(AValue: Boolean);
begin
  RDWState.FRaiseErrors := AValue;
end;

function TRALMigRDWDataSetHelper.GetUpdateTableName: string;
begin
  Result := string(UpdateTable);
end;

function TRALMigRDWDataSetHelper.GetTableName: string;
begin
  Result := string(UpdateTable);
end;

procedure TRALMigRDWDataSetHelper.SetTableName(const AValue: string);
begin
  Active := False;
  UpdateTableName := Trim(AValue);
  SQL.Text := 'select * from ' + Trim(AValue);
end;

procedure TRALMigRDWDataSetHelper.SetUpdateTableName(const AValue: string);
begin
  UpdateTable := StringRAL(AValue);
  if Trim(AValue) <> '' then
    SetLocal(False);
end;

end.
