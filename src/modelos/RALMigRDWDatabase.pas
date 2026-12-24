{ RALMigRDWDatabase - written by the PascalRAL migrator.

  In REST DataWare a TRESTDWPoolerDB of the server data module lets the remote
  datasets of the clients reach the database, through the connection component the
  driver points to. In RAL that is a TRALDBModule linked to the server, with its own
  connections. This unit makes that module from what your data module already has:
    - it answers at /DataModuleClass.PoolerName, the name the clients already use;
    - each connection takes its settings from the connection component of a new data
      module, after its BeforeConnect, so the code that chooses the database keeps
      working; AfterConnect is called with the connection that was opened;
    - RDWPooler(DataModule, 'Name').Active switches the access on and off.

  The clients of RDW send their own SQL. RAL refuses it (HTTP 403) until the server says
  which statements run, and so does this module: give RALMigRDWDatabaseLink a method of
  yours in AOnValidateSQL. The stored procedures are closed too, until AOnValidateProc:

    class procedure TDM.CheckSQL(ASender: TObject; ARequest: TRALRequest;
      const ASQL: StringRAL; var AAllow: Boolean);
    begin
      AAllow := (ASQL = 'select * from CUSTOMERS') or (ASQL = 'select * from ORDERS');
    end;

  Accept only what your clients send: a statement accepted runs with all the rights of the
  database user. Keep the authentication of the server on. }
unit RALMigRDWDatabase;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALServer, RALTypes, RALDBBase, RALDBModule;

type
  /// The switch of one pooler of a data module class, on every server it is linked to.
  TRALMigRDWPooler = class
  private
    FActive: Boolean;
    FClass: TClass;
    FName: string;
    FOffMessage: string;
  public
    /// False: the requests of the remote datasets are answered with PoolerOffMessage.
    property Active: Boolean read FActive write FActive;
    property PoolerOffMessage: string read FOffMessage write FOffMessage;
  end;

  /// The database module of one pooler.
  TRALMigRDWDatabase = class(TRALDBModule)
  private
    FClass: TComponentClass;
    FConnection: string;
    FLock: TCriticalSection;
    FPooler: TRALMigRDWPooler;
    procedure EchoPooler(ARequest: TRALDBRequest; AResponse: TRALDBResponse);
    function FindConnection(AModule: TComponent): TComponent;
    function NewConnection(ASender: TObject): TRALDBBase;
    procedure ReadLibrary(AModule: TComponent; const AKind: string);
    procedure ReadSettings(AModule, AConnection: TComponent);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property Pooler: TRALMigRDWPooler read FPooler;
  end;

{ The database module of the pooler APooler of the data module class AClass, on
  AServer; made on the first call. AConnection is the connection component of that
  data module ('Name', or 'OtherModule.Name'), ADatabaseLink the RAL driver: FireDAC,
  Zeos or SQLDB. APrefixes is a list separated by commas ('/', '/,/context'). Answers
  the module of the last prefix.
  AOnValidateSQL says which statements of the clients run; without it they are all
  refused. AOnValidateProc opens the stored procedures and says which ones run. Both go
  to the module of every prefix. }
function RALMigRDWDatabaseLink(AServer: TRALServer; AClass: TComponentClass;
  const APooler, AConnection, ADatabaseLink, APrefixes: string;
  AOnValidateSQL: TRALDBOnValidateSQL = nil;
  AOnValidateProc: TRALDBOnValidateProc = nil): TRALMigRDWDatabase;

/// The switch of the pooler AName of the class of AModule.
function RDWPooler(AModule: TComponent; const AName: string): TRALMigRDWPooler;

implementation

uses
  TypInfo, RALMIMETypes, RALStorageBIN, RALStorageJSON;

var
  GPoolers: TList;
  GPoolersLock: TCriticalSection;

function PoolerOf(AClass: TClass; const AName: string): TRALMigRDWPooler;
var
  vInt: Integer;
begin
  GPoolersLock.Enter;
  try
    for vInt := 0 to GPoolers.Count - 1 do
    begin
      Result := TRALMigRDWPooler(GPoolers[vInt]);
      if (Result.FClass = AClass) and SameText(Result.FName, AName) then
        Exit;
    end;
    Result := TRALMigRDWPooler.Create;
    Result.FActive := True;
    Result.FClass := AClass;
    Result.FName := AName;
    Result.FOffMessage := 'RESTPooler not active.';
    GPoolers.Add(Result);
  finally
    GPoolersLock.Leave;
  end;
end;

function RDWPooler(AModule: TComponent; const AName: string): TRALMigRDWPooler;
begin
  Result := PoolerOf(AModule.ClassType, AName);
end;

function RALMigRDWDatabaseLink(AServer: TRALServer; AClass: TComponentClass;
  const APooler, AConnection, ADatabaseLink, APrefixes: string;
  AOnValidateSQL: TRALDBOnValidateSQL;
  AOnValidateProc: TRALDBOnValidateProc): TRALMigRDWDatabase;
var
  vPrefixes: TStringList;
  vInt, vPos: Integer;
  vDomain: string;
begin
  if AServer = nil then
    raise Exception.Create('RALMigRDWDatabase: the server was not created yet');
  // ApplyUpdates(Error) of the clients shows the message of the database, as in RDW
  AServer.HideErrorDetails := False;
  Result := nil;
  vPrefixes := TStringList.Create;
  try
    vPrefixes.Delimiter := ',';
    vPrefixes.StrictDelimiter := True;
    vPrefixes.DelimitedText := APrefixes;
    for vPos := 0 to vPrefixes.Count - 1 do
    begin
      vDomain := Trim(vPrefixes[vPos]);
      while (vDomain <> '') and (vDomain[Length(vDomain)] = '/') do
        Delete(vDomain, Length(vDomain), 1);
      vDomain := vDomain + '/' + AClass.ClassName + '.' + APooler;
      Result := nil;
      for vInt := 0 to AServer.ComponentCount - 1 do
        if (AServer.Components[vInt] is TRALMigRDWDatabase) and
           SameText(string(TRALMigRDWDatabase(AServer.Components[vInt]).Domain), vDomain) then
          Result := TRALMigRDWDatabase(AServer.Components[vInt]);
      if Result <> nil then
        Continue;
      Result := TRALMigRDWDatabase.Create(AServer);
      Result.FClass := AClass;
      Result.FConnection := AConnection;
      Result.FPooler := PoolerOf(AClass, APooler);
      Result.DatabaseLink := ADatabaseLink;
      Result.OnValidateSQL := AOnValidateSQL;
      if Assigned(AOnValidateProc) then
      begin
        Result.OnValidateProc := AOnValidateProc;
        Result.ProcOptions.Enabled := True;
      end;
      Result.Domain := StringRAL(vDomain);
      Result.Server := AServer;
    end;
  finally
    FreeAndNil(vPrefixes);
  end;
end;

function HasProp(AObject: TObject; const AName: string): Boolean;
begin
  Result := (AObject <> nil) and IsPublishedProp(AObject, AName);
end;

{ the first of ANames that AObject publishes, as text }
function TextProp(AObject: TObject; const ANames: array of string): string;
var
  vInt: Integer;
begin
  Result := '';
  for vInt := Low(ANames) to High(ANames) do
    if HasProp(AObject, ANames[vInt]) then
    begin
      Result := GetStrProp(AObject, ANames[vInt]);
      Exit;
    end;
end;

function ListProp(AObject: TObject; const AName: string): TStrings;
var
  vList: TObject;
begin
  Result := nil;
  if not HasProp(AObject, AName) then
    Exit;
  vList := GetObjectProp(AObject, AName);
  if vList is TStrings then
    Result := TStrings(vList);
end;

{ calls the event AName of AConnection, if there is one, with ASender }
procedure Fire(AConnection: TComponent; const AName: string; ASender: TObject);
var
  vMethod: TMethod;
begin
  if not HasProp(AConnection, AName) then
    Exit;
  vMethod := GetMethodProp(AConnection, AName);
  if vMethod.Code <> nil then
    TNotifyEvent(vMethod)(ASender);
end;

{ the options FireDAC keeps in the connection (map rules, macros, transactions) }
procedure CopyOptions(ASource, ADest: TComponent);
const
  COptions: array[0..3] of string = ('FormatOptions', 'ResourceOptions', 'TxOptions', 'UpdateOptions');
var
  vInt: Integer;
  vFrom, vTo: TObject;
begin
  if (ADest = nil) or (ASource.ClassType <> ADest.ClassType) then
    Exit;
  for vInt := Low(COptions) to High(COptions) do
    if HasProp(ASource, COptions[vInt]) then
    begin
      vFrom := GetObjectProp(ASource, COptions[vInt]);
      vTo := GetObjectProp(ADest, COptions[vInt]);
      if (vFrom is TPersistent) and (vTo is TPersistent) then
        TPersistent(vTo).Assign(TPersistent(vFrom));
    end;
end;

{ RDW sent every NUMERIC and DECIMAL column as a float, and the persistent fields of the
  forms are TFloatField. FireDAC would send them as BCD, which such a field refuses. The
  rules of the project itself, copied before, come first }
procedure NumbersAsFloat(AConnection: TComponent);
const
  CTypes: array[0..1] of string = ('dtBCD', 'dtFmtBCD');
var
  vFormat, vRules: TObject;
  vRule: TCollectionItem;
  vInt: Integer;
begin
  if not HasProp(AConnection, 'FormatOptions') then
    Exit;
  vFormat := GetObjectProp(AConnection, 'FormatOptions');
  if not HasProp(vFormat, 'MapRules') then
    Exit;
  // first: without rules of its own the connection answers with those of FDManager
  SetOrdProp(vFormat, 'OwnMapRules', 1);
  vRules := GetObjectProp(vFormat, 'MapRules');
  if not (vRules is TCollection) then
    Exit;
  for vInt := Low(CTypes) to High(CTypes) do
  begin
    vRule := TCollection(vRules).Add;
    SetEnumProp(vRule, 'SourceDataType', CTypes[vInt]);
    SetEnumProp(vRule, 'TargetDataType', 'dtDouble');
  end;
end;

{ TRALMigRDWDatabase }

constructor TRALMigRDWDatabase.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLock := TCriticalSection.Create;
  Pool.OnCreateConnection := NewConnection;
  // what the client asks when its connection is opened
  CreateDBRoute('echopooler', EchoPooler, 'Whether the pooler is on').AllowedMethods := [amGET, amOPTIONS];
end;

procedure TRALMigRDWDatabase.EchoPooler(ARequest: TRALDBRequest; AResponse: TRALDBResponse);
begin
  if FPooler.Active then
    AResponse.Core.Answer(200, ARequest.Core.ClientInfo.IP, rctTEXTPLAIN)
  else
    AResponse.Core.Answer(503, StringRAL(FPooler.PoolerOffMessage), rctTEXTPLAIN);
end;

destructor TRALMigRDWDatabase.Destroy;
begin
  { out of the server first: no request is left using what is freed here }
  Server := nil;
  inherited Destroy;
  FreeAndNil(FLock);
end;

function TRALMigRDWDatabase.FindConnection(AModule: TComponent): TComponent;
var
  vPos: Integer;
  vOwner: TComponent;
begin
  vPos := Pos('.', FConnection);
  if vPos = 0 then
    Result := AModule.FindComponent(FConnection)
  else
  begin
    Result := nil;
    vOwner := {$IFDEF FPC}FindGlobalComponent{$ELSE}Classes.FindGlobalComponent{$ENDIF}(Copy(FConnection, 1, vPos - 1));
    if vOwner <> nil then
      Result := vOwner.FindComponent(Copy(FConnection, vPos + 1, MaxInt));
  end;
  if Result = nil then
    raise Exception.CreateFmt('RALMigRDWDatabase: %s has no connection called %s',
      [FClass.ClassName, FConnection]);
end;

{ the client library named in a FireDAC driver link of the data module }
procedure TRALMigRDWDatabase.ReadLibrary(AModule: TComponent; const AKind: string);
var
  vInt: Integer;
  vText: string;
begin
  LibLocation := '';
  for vInt := 0 to AModule.ComponentCount - 1 do
    if Pos('phys' + AKind + 'driverlink', LowerCase(AModule.Components[vInt].ClassName)) > 0 then
    begin
      vText := TextProp(AModule.Components[vInt], ['VendorLib']);
      if vText <> '' then
        LibLocation := vText;
    end;
end;

procedure TRALMigRDWDatabase.ReadSettings(AModule, AConnection: TComponent);
var
  vParams: TStrings;
  vKind, vText: string;

  function Param(const AName: string): string;
  begin
    Result := '';
    if vParams <> nil then
      Result := Trim(vParams.Values[AName]);
  end;

begin
  vParams := ListProp(AConnection, 'Params');
  if vParams = nil then
    vParams := ListProp(AConnection, 'Properties');
  if vParams <> nil then
    ConnectionParams.Assign(vParams)
  else
    ConnectionParams.Clear;
  if SameText(DatabaseLink, 'FireDAC') then
  begin
    if (Param('ConnectionDef') <> '') or (TextProp(AConnection, ['ConnectionDefName']) <> '') then
      raise Exception.CreateFmt('RALMigRDWDatabase: %s uses ConnectionDefName: write its settings in Params',
        [AConnection.Name]);
    vKind := Param('DriverID');
    if vKind = '' then
      vKind := TextProp(AConnection, ['DriverName']);
    Database := StringRAL(Param('Database'));
    Hostname := StringRAL(Param('Server'));
    Username := StringRAL(Param('User_Name'));
    Password := StringRAL(Param('Password'));
    Port := StrToIntDef(Param('Port'), 0);
    CharacterSet := StringRAL(Param('CharacterSet'));
    // without a charset the connection of the project used none
    if (CharacterSet = '') and (SameText(vKind, 'FB') or SameText(vKind, 'IB')) then
      CharacterSet := 'NONE';
    ReadLibrary(AModule, LowerCase(vKind));
  end
  else
  begin
    vKind := TextProp(AConnection, ['Protocol', 'ConnectorType']);
    if vKind = '' then
      vKind := AConnection.ClassName;
    Database := StringRAL(TextProp(AConnection, ['Database', 'DatabaseName']));
    Hostname := StringRAL(TextProp(AConnection, ['HostName']));
    Username := StringRAL(TextProp(AConnection, ['User', 'UserName']));
    Password := StringRAL(TextProp(AConnection, ['Password']));
    CharacterSet := StringRAL(TextProp(AConnection, ['ClientCodepage', 'CharSet']));
    if (CharacterSet = '') and (Param('codepage') <> '') then
      CharacterSet := StringRAL(Param('codepage'));
    vText := TextProp(AConnection, ['LibraryLocation']);
    if vText <> '' then
      LibLocation := vText;
    Port := StrToIntDef(Param('Port'), 0);
    if HasProp(AConnection, 'Port') then
      Port := GetOrdProp(AConnection, 'Port');
  end;
  vKind := LowerCase(vKind);
  if Pos('sqlite', vKind) > 0 then
    DatabaseType := dtSQLite
  else if (Pos('mysql', vKind) > 0) or (Pos('maria', vKind) > 0) then
    DatabaseType := dtMySQL
  else if (Pos('pg', vKind) = 1) or (Pos('postgre', vKind) > 0) or (Pos('tpq', vKind) = 1) then
    DatabaseType := dtPostgreSQL
  else
    DatabaseType := dtFirebird;
end;

function TRALMigRDWDatabase.NewConnection(ASender: TObject): TRALDBBase;
var
  vModule, vConnection, vNative: TComponent;
begin
  vModule := FClass.Create(nil);
  try
    if not FPooler.Active then
      raise Exception.Create(FPooler.PoolerOffMessage);
    vConnection := FindConnection(vModule);
    // open already: the event ran when it opened
    if not (HasProp(vConnection, 'Connected') and (GetOrdProp(vConnection, 'Connected') <> 0)) then
      Fire(vConnection, 'BeforeConnect', vConnection);
    FLock.Enter;
    try
      ReadSettings(vModule, vConnection);
      Result := FindDatabaseDriver(nil, nil);
    finally
      FLock.Leave;
    end;
    try
      // connected on the way out
      vNative := Result.GetNativeConnection;
      CopyOptions(vConnection, vNative);
      NumbersAsFloat(vNative);
      if vNative <> nil then
        Fire(vConnection, 'AfterConnect', vNative);
    except
      FreeAndNil(Result);
      raise;
    end;
  finally
    FreeAndNil(vModule);
  end;
end;

procedure FreePoolers;
var
  vInt: Integer;
begin
  for vInt := 0 to GPoolers.Count - 1 do
    TObject(GPoolers[vInt]).Free;
  FreeAndNil(GPoolers);
  FreeAndNil(GPoolersLock);
end;

initialization
  GPoolers := TList.Create;
  GPoolersLock := TCriticalSection.Create;

finalization
  FreePoolers;

end.
