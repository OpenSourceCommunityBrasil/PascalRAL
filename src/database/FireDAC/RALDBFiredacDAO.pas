/// A FireDAC connection whose commands run on a remote DBWare server.
unit RALDBFiredacDAO;

interface

{$I ..\..\core\PascalRAL.inc}

uses
  System.SysUtils, System.Classes, Data.DB, System.TypInfo, System.Variants,
  Firedac.Stan.Def, Firedac.Stan.StorageBin, Firedac.DApt, Firedac.comp.Client,
  Firedac.comp.DataSet,
  { Linux first: PascalRAL.inc defines HAS_FMX for every LINUX64, and the
    FireDAC there ships the console wait cursor only - FMXUI.Wait made the unit
    stop compiling on Linux }
  {$IFDEF RALLinux}FireDAC.ConsoleUI.Wait,
  {$ELSE}{$IFDEF HAS_FMX}Firedac.FMXUI.Wait, {$ELSE}Firedac.VCLUI.Wait, {$ENDIF}
  {$ENDIF}
  Firedac.Stan.Intf,
  RALExceptions, RALErrorCodes, RALClient, RALRoutes, RALTypes, RALStorageTypes,
  RALServer, RALDBBase, RALRequest, RALResponse, RALConsts,
  System.SyncObjs;

type

  /// Fires when a remote call of a TRALFDQuery ends, with its exception or nil.
  TOnQueryRemoteFinish = procedure(ASender: TObject; AException: Exception) of object;

  {$IF Declared(pidAllPlatforms)}[ComponentPlatforms(pidAllPlatforms)]{$IFEND}
  /// A FireDAC query whose Open, ExecSQL and ApplyUpdates can run on a RAL server.
  TRALFDQuery = class(TFDQuery)
  private
    /// The exception of the last remote call, or nil.
    vException: Exception;
    vOnQueryRemoteFinish: TOnQueryRemoteFinish;
    vQueryBehavior: TRALExecBehavior;
    vRALClient: TRALClient;
    vRALFDConnectionServer: StringRAL;
    vRowsAffectedRemote: Int64;
  protected
    /// Takes the answer of ApplyUpdatesRemote.
    procedure ApplyUpdatesRemoteResponse(Sender: TObject; AResponse: TRALResponse;
      AException: StringRAL);
    /// Takes the answer of ExecSQLRemote.
    procedure ExecSQLRemoteResponse(Sender: TObject; AResponse: TRALResponse;
      AException: StringRAL);
    /// needed to properly remove assignment in design-time.
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    /// Takes the answer of OpenRemote and loads it.
    procedure OpenRemoteResponse(Sender: TObject; AResponse: TRALResponse;
      AException: StringRAL);
    procedure SetOnQueryRemoteFinish(const value: TOnQueryRemoteFinish);
    procedure SetRALClient(const value: TRALClient);
    procedure SetRALFDConnectionServer(const value: StringRAL);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Sends the cached updates to the server.
    procedure ApplyUpdatesRemote;
    /// Runs the SQL on the server.
    procedure ExecSQLRemote;
    /// Opens the SQL on the server and loads the answer.
    procedure OpenRemote;
  published
    /// Fires when a remote call ends.
    property OnQueryRemoteFinish: TOnQueryRemoteFinish read vOnQueryRemoteFinish
      write SetOnQueryRemoteFinish;
    /// The thread the remote calls run on.
    property QueryBehavior: TRALExecBehavior read vQueryBehavior write vQueryBehavior
      default ebSingleThread;
    /// The client the remote calls go through.
    property RALClient: TRALClient read vRALClient write SetRALClient;
    /// The route of the TRALFDConnection on the server.
    property RALFDConnectionServer: StringRAL read vRALFDConnectionServer
      write SetRALFDConnectionServer;
    /// The rows the last remote call affected.
    property RowsAffectedRemote: Int64RAL read vRowsAffectedRemote;
  end;

  /// Fires when a statement of the server fails.
  TOnQueryError = procedure(ASender, AInitiator: TObject; var AException: Exception)
    of object;
  /// Fires after the server opens a query.
  TOnQueryAfterOpen = procedure(DataSet: TDataSet) of object;

  {$IF Declared(pidAllPlatforms)}[ComponentPlatforms(pidAllPlatforms)]{$IFEND}
  { A FireDAC connection that serves its queries to TRALFDQuery clients through a RAL
    server. Each request runs on a clone of it (CloneConnection), opened and closed
    there: give it a FireDAC connection definition with Pooled=True
    (ConnectionDefName, and FireDAC.Stan.Pool in the application), or every request
    connects and logs in to the database. }
  TRALFDConnection = class(TFDConnection)
  private
    vAllowAnySQL: boolean;
    vDriverName: StringRAL;
    vOnQueryAfterOpen: TOnQueryAfterOpen;
    vOnQueryError: TOnQueryError;
    vOnValidateApplyUpdates: TRALDBOnValidateSQL;
    vOnValidateSQL: TRALDBOnValidateSQL;
    /// The internal module with the query route.
    vRALModule: TRALModuleRoutes;
    vRALServer: TRALServer;

    /// Asks OnValidateApplyUpdates; with only OnValidateSQL assigned, refuses.
    procedure CheckApplyUpdates(ARequest: TRALRequest; const ASQL: StringRAL);
    /// Asks OnValidateSQL, or AllowAnySQL when it is not assigned; raises when refused.
    procedure CheckSQL(ARequest: TRALRequest; const ASQL: StringRAL);
    procedure SetDriverName(const value: StringRAL);
    procedure SetOnQueryAfterOpen(const value: TOnQueryAfterOpen);
    procedure SetOnQueryError(const value: TOnQueryError);
    procedure SetRALServer(const value: TRALServer);
    /// Answers the request of a TRALFDQuery.
    procedure OnReplyQuery(ARequest: TRALRequest; AResponse: TRALResponse);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    { Runs every statement a TRALFDQuery sends when OnValidateSQL is not
      assigned, as RAL 1.x did. False (the default) answers them 403 until
      OnValidateSQL says which run. Only for a server where every caller may do
      anything the connection user can }
    property AllowAnySQL: boolean read vAllowAnySQL write vAllowAnySQL default False;
    /// The FireDAC driver.
    property DriverName: StringRAL read vDriverName write SetDriverName;
    /// Fires after a query is opened for a client.
    property OnQueryAfterOpen: TOnQueryAfterOpen read vOnQueryAfterOpen
      write SetOnQueryAfterOpen;
    /// Fires when a statement fails.
    property OnQueryError: TOnQueryError read vOnQueryError write SetOnQueryError;
    { Fired for an ApplyUpdates, after OnValidateSQL accepted its SELECT: ASQL
      is that SELECT, and saying yes lets the client insert, change and delete
      rows of the tables behind it. With OnValidateSQL assigned and this one
      not, ApplyUpdates is refused - a validator that only ever saw a SELECT
      cannot have meant to allow writes }
    property OnValidateApplyUpdates: TRALDBOnValidateSQL read vOnValidateApplyUpdates
      write vOnValidateApplyUpdates;
    { Fired before a statement that came over the wire reaches the database.
      The DAO route carries whatever SQL the client sends, so without this the
      caller can run anything the connection user is allowed to run. Set AAllow
      to False and the request gets a 403, nothing is executed; not assigned,
      AllowAnySQL decides.
      ApplyUpdates passes its SELECT here too, but what it runs are the
      INSERT/UPDATE/DELETE FireDAC builds on the server from the client's
      delta - see OnValidateApplyUpdates }
    property OnValidateSQL: TRALDBOnValidateSQL read vOnValidateSQL
      write vOnValidateSQL;
    /// The server the connection answers on.
    property RALServer: TRALServer read vRALServer write SetRALServer;
  end;

resourcestring
  /// Error: the request type is unknown.
  emTypeNotImplemented = 'Type not Implemented.';
  /// Error: no RALServer is assigned.
  emInvalidServer = 'RALServer not configured.';
  /// Error: ApplyUpdates refused because only OnValidateSQL is assigned.
  emApplyUpdatesNotValidated = 'ApplyUpdates refused: OnValidateSQL is assigned and ' +
    'OnValidateApplyUpdates is not.';

/// Registers the FireDAC DAO components.
procedure Register;

implementation

{ Reads the AffectedRows the server sent back, by name and then anonymously.

  OnReplyQuery answers Type='1' (ApplyUpdates) and Type='2' (ExecSQL) with a
  single body param. EncodeBody skips multipart for a lone body param and sends
  the raw value, so the param name never reaches the wire and DecodeBody names
  whatever arrives 'ral_body', so the lookup by name finds nothing. Type='0'
  (Open) answers with two params (Stream + AffectedRows), multipart preserves
  both names, and the lookup by name works there.

  Both getters are nil-safe, so an answer carrying neither lands in
  StrToInt(''), which raises instead of reporting 0. }
function AffectedRowsFromResponse(AResponse: TRALResponse): StringRAL;
begin
  Result := AResponse.ParamByName('AffectedRows').AsString;
  if Result = '' then
    Result := AResponse.Body.AsString;
end;

{ TRALFDQueryMT }

constructor TRALFDQuery.Create(AOwner: TComponent);
begin
  vRALClient := nil;
  vException := nil;

  { the same default TRALClient.Get/Post carry: synchronous, results readable
    on the next line; ebMultiThread is one assignment away for a form that
    must not block }
  vQueryBehavior := ebSingleThread;

  inherited;
end;

destructor TRALFDQuery.Destroy;
begin
  inherited;
end;

procedure TRALFDQuery.ExecSQLRemoteResponse(Sender: TObject; AResponse: TRALResponse;
  AException: StringRAL);
begin
  try
    try
      if AException <> '' then
        raise ERALException.Create(string(AException));

      if AResponse.StatusCode = HTTP_OK then
      begin
        Self.vRowsAffectedRemote := StrToInt(string(AffectedRowsFromResponse(AResponse)));
      end
      else
        raise ERALException.Create(string(RALDBResponseError(AResponse)));
    except
      on e: Exception do
      begin
        Self.Close;

        vException := ERALException.CreateCopy(e);
      end;
    end;
  finally
    if Assigned(OnQueryRemoteFinish) then
      OnQueryRemoteFinish(Self, vException);
  end;
end;

procedure TRALFDQuery.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  if (Operation = opRemove) and (AComponent = vRALClient) then
    vRALClient := nil;
  inherited Notification(AComponent, Operation);
end;

procedure TRALFDQuery.ExecSQLRemote;
var
  vBinaryWriter: TBinaryWriter;
  vStreamAux: TMemoryStream;
  vStringStreamAux: TStringStream;
  vBytesAux: TArray<Byte>;
  vRaise: Exception;
  i, x, t: integer;
begin
  // leftover from a previous call: dropping it here keeps ebSingleThread from
  // raising an exception that belongs to an earlier request.
  FreeAndNil(vException);

  try
    try
      vBinaryWriter := nil;
      vStreamAux := nil;
      vStringStreamAux := nil;

      vStreamAux := TMemoryStream.Create;
      vBinaryWriter := TBinaryWriter.Create(vStreamAux);
      vStringStreamAux := TStringStream.Create(SQL.Text, TEncoding.UTF8);
      vStringStreamAux.Position := 0;

      vRALClient.Request.Clear;
      vRALClient.Request.Params.AddParam('SQL', vStringStreamAux, rpkBODY);
      vRALClient.Request.Params.AddParam('ParamCount', StringRAL(Self.Params.Count.ToString), rpkBODY);

      for i := 0 to Self.Params.Count - 1 do
      begin
        SetLength(vBytesAux, Self.Params[i].GetDataSize);

        Self.Params[i].GetData(PByte(vBytesAux));

        { GetData hands the string over with its terminator, and the server
          feeds that buffer to SetData with a length: the terminator goes
          here, for ftWideString as for varString. Wide strings lose zero
          pairs, never a lone byte: the high byte of a real character can be
          zero. }
        if not Self.Params[i].IsNull then
        begin
          t := 0;
          case Self.Params[i].DataType of
            ftString, ftFixedChar, ftMemo:
              for x := High(vBytesAux) downto 0 do
              begin
                if vBytesAux[x] = 0 then
                  t := t + 1
                else
                  break;
              end;
            ftWideString, ftFixedWideChar, ftWideMemo:
              begin
                x := High(vBytesAux);
                while (x >= 1) and (vBytesAux[x] = 0) and (vBytesAux[x - 1] = 0) do
                begin
                  t := t + 2;
                  x := x - 2;
                end;
              end;
          end;
          SetLength(vBytesAux, Length(vBytesAux) - t);
        end;

        if Self.Params[i].IsNull then
          vRALClient.Request.Params.AddParam('N' + StringRAL(i.ToString), 'true', rpkBODY)
        else
          vRALClient.Request.Params.AddParam('N' + StringRAL(i.ToString), 'false', rpkBODY);

        TMemoryStream(vStreamAux).Clear;
        vBinaryWriter.Write(vBytesAux);
        vStreamAux.Position := 0;

        vRALClient.Request.Params.AddParam('P' + StringRAL(i.ToString), vStreamAux, rpkBODY);

        vRALClient.Request.Params.AddParam('F' + StringRAL(i.ToString), RALFieldTypeName(Self.Params[i].DataType), rpkBODY);
      end;

      vRALClient.Request.Params.AddParam('Type', '2', rpkBODY);

      vRALClient.Post(vRALFDConnectionServer + 'Route/Query', ExecSQLRemoteResponse,
                      Self.QueryBehavior);
    except
      on e: Exception do
      begin
        Self.Close;

        vException := ERALException.CreateCopy(e);
      end;
    end;
  finally
    FreeAndNil(vBinaryWriter);
    FreeAndNil(vStreamAux);
    FreeAndNil(vStringStreamAux);
    Finalize(vBytesAux);

    if QueryBehavior = ebSingleThread then
    begin
      if Assigned(vException) then
      begin
        // ownership passes to the RTL on raise, so clear the field first -
        // otherwise the next call would raise an already freed object.
        vRaise := vException;
        vException := nil;
        raise vRaise;
      end;
    end;
  end;
end;

procedure TRALFDQuery.ApplyUpdatesRemoteResponse(Sender: TObject; AResponse: TRALResponse;
  AException: StringRAL);
begin
  try
    try
      if AException <> '' then
        raise ERALException.Create(string(AException));

      if AResponse.StatusCode = HTTP_OK then
      begin
        Self.CommitUpdates;

        Self.vRowsAffectedRemote := StrToInt(string(AffectedRowsFromResponse(AResponse)));
      end
      else
        raise ERALException.Create(string(RALDBResponseError(AResponse)));
    except
      on e: Exception do
      begin
        Self.Close;

        vException := ERALException.CreateCopy(e);
      end;
    end;
  finally
    if Assigned(OnQueryRemoteFinish) then
      OnQueryRemoteFinish(Self, vException);
  end;
end;

procedure TRALFDQuery.ApplyUpdatesRemote;
var
  vAuxMemTable: TFDMemTable;
  vBinaryWriter: TBinaryWriter;
  vStreamAux: TMemoryStream;
  vStringStreamAux: TStringStream;
  vBytesAux: TArray<Byte>;
  vRaise: Exception;
  i, x, t: integer;
begin
  // leftover from a previous call: dropping it here keeps ebSingleThread from
  // raising an exception that belongs to an earlier request.
  FreeAndNil(vException);

  try
    try
      vBinaryWriter := nil;
      vStreamAux := nil;
      vStringStreamAux := nil;
      vAuxMemTable := nil;

      { nil owner: the memtable is freed in the finally below, so owning it only
        costs an insert and a remove on the query's own component list - and two
        ebMultiThread calls on the same query would do it at the same time. }
      vAuxMemTable := TFDMemTable.Create(nil);
      vStreamAux := TMemoryStream.Create;
      vBinaryWriter := TBinaryWriter.Create(vStreamAux);
      vStringStreamAux := TStringStream.Create(SQL.Text, TEncoding.UTF8);
      vStringStreamAux.Position := 0;

      vRALClient.Request.Clear;
      vRALClient.Request.Params.AddParam('SQL', vStringStreamAux, rpkBODY);
      vRALClient.Request.Params.AddParam('ParamCount', StringRAL(Self.Params.Count.ToString), rpkBODY);

      for i := 0 to Self.Params.Count - 1 do
      begin
        SetLength(vBytesAux, Self.Params[i].GetDataSize);

        Self.Params[i].GetData(PByte(vBytesAux));

        { same rule as ExecSQLRemote: strip the terminator GetData hands over,
          by byte for ANSI strings and by zero PAIR for wide ones }
        if not Self.Params[i].IsNull then
        begin
          t := 0;
          case Self.Params[i].DataType of
            ftString, ftFixedChar, ftMemo:
              for x := High(vBytesAux) downto 0 do
              begin
                if vBytesAux[x] = 0 then
                  t := t + 1
                else
                  break;
              end;
            ftWideString, ftFixedWideChar, ftWideMemo:
              begin
                x := High(vBytesAux);
                while (x >= 1) and (vBytesAux[x] = 0) and (vBytesAux[x - 1] = 0) do
                begin
                  t := t + 2;
                  x := x - 2;
                end;
              end;
          end;
          SetLength(vBytesAux, Length(vBytesAux) - t);
        end;

        if Self.Params[i].IsNull then
          vRALClient.Request.Params.AddParam('N' + StringRAL(i.ToString), 'true', rpkBODY)
        else
          vRALClient.Request.Params.AddParam('N' + StringRAL(i.ToString), 'false', rpkBODY);

        TMemoryStream(vStreamAux).Clear;
        vBinaryWriter.Write(vBytesAux);
        vStreamAux.Position := 0;

        vRALClient.Request.Params.AddParam('P' + StringRAL(i.ToString), vStreamAux, rpkBODY);

        vRALClient.Request.Params.AddParam('F' + StringRAL(i.ToString), RALFieldTypeName(Self.Params[i].DataType), rpkBODY);
      end;

      vRALClient.Request.Params.AddParam('Type', '1', rpkBODY);

      vStreamAux.Clear;

      vAuxMemTable.Data := Self.Delta;
      vAuxMemTable.SaveToStream(vStreamAux, sfBinary);
      vStreamAux.Position := 0;

      vRALClient.Request.Params.AddParam('Stream', vStreamAux, rpkBODY);

      vRALClient.Post(vRALFDConnectionServer + 'Route/Query', ApplyUpdatesRemoteResponse,
                      Self.QueryBehavior);
    except
      on e: Exception do
      begin
        Self.Close;

        vException := ERALException.CreateCopy(e);
      end;
    end;
  finally
    FreeAndNil(vAuxMemTable);
    FreeAndNil(vBinaryWriter);
    FreeAndNil(vStreamAux);
    FreeAndNil(vStringStreamAux);
    Finalize(vBytesAux);

    if QueryBehavior = ebSingleThread then
    begin
      if Assigned(vException) then
      begin
        // ownership passes to the RTL on raise, so clear the field first -
        // otherwise the next call would raise an already freed object.
        vRaise := vException;
        vException := nil;
        raise vRaise;
      end;
    end;
  end;
end;

procedure TRALFDQuery.OpenRemoteResponse(Sender: TObject; AResponse: TRALResponse;
  AException: StringRAL);
var
  vStreamAux: TStream;
begin
  try
    try
      if AException <> '' then
        raise ERALException.Create(string(AException));

      if AResponse.StatusCode = HTTP_OK then
      begin
        { the param's own stream, not a copy }
        vStreamAux := AResponse.ParamByName('Stream').Content;
        if vStreamAux <> nil then
          vStreamAux.Position := 0;

        if Assigned(Self.Connection) = false then
        begin
          Self.Connection := TFDConnection.Create(Self);
        end;

        { loaded on the thread that delivers the answer - the main one under
          ebMultiThread, the caller's under ebSingleThread - as the memtables
          do, and as TFDQuery.Open itself does. Not through Synchronize: under
          ebSingleThread the main thread may be blocked (TTask.Wait) or run no
          loop (a service, a console program), and WakeMainThread does not
          tell those apart, since this unit links Vcl.Forms through the
          FireDAC wait cursor. A dataset bound to controls is opened from the
          main thread, here as with FireDAC }
        Self.LoadFromStream(vStreamAux, TFDStorageFormat.sfBinary);

        Self.vRowsAffectedRemote := StrToInt(string(AffectedRowsFromResponse(AResponse)));

        Self.CachedUpdates := true;
      end
      else
        raise ERALException.Create(string(RALDBResponseError(AResponse)));
    except
      on e: Exception do
      begin
        Self.Close;

        vException := ERALException.CreateCopy(e);
      end;
    end;
  finally
    if Assigned(OnQueryRemoteFinish) then
      OnQueryRemoteFinish(Self, vException);
  end;
end;

procedure TRALFDQuery.OpenRemote;
var
  vBinaryWriter: TBinaryWriter;
  vStreamAux: TStream;
  vStringStreamAux: TStringStream;
  vBytesAux: TArray<Byte>;
  vRaise: Exception;
  i, x, t: integer;
begin
  // leftover from a previous call: dropping it here keeps ebSingleThread from
  // raising an exception that belongs to an earlier request.
  FreeAndNil(vException);

  try
    try
      vBinaryWriter := nil;
      vStreamAux := nil;
      vStringStreamAux := nil;

      vStreamAux := TMemoryStream.Create;
      vBinaryWriter := TBinaryWriter.Create(vStreamAux);
      vStringStreamAux := TStringStream.Create(SQL.Text, TEncoding.UTF8);
      vStringStreamAux.Position := 0;

      vRALClient.Request.Clear;
      vRALClient.Request.Params.AddParam('SQL', vStringStreamAux, rpkBODY);
      vRALClient.Request.Params.AddParam('ParamCount', StringRAL(Self.Params.Count.ToString), rpkBODY);

      for i := 0 to Self.Params.Count - 1 do
      begin
        SetLength(vBytesAux, Self.Params[i].GetDataSize);

        Self.Params[i].GetData(PByte(vBytesAux));

        { same rule as ExecSQLRemote: strip the terminator GetData hands over,
          by byte for ANSI strings and by zero PAIR for wide ones }
        if not Self.Params[i].IsNull then
        begin
          t := 0;
          case Self.Params[i].DataType of
            ftString, ftFixedChar, ftMemo:
              for x := High(vBytesAux) downto 0 do
              begin
                if vBytesAux[x] = 0 then
                  t := t + 1
                else
                  break;
              end;
            ftWideString, ftFixedWideChar, ftWideMemo:
              begin
                x := High(vBytesAux);
                while (x >= 1) and (vBytesAux[x] = 0) and (vBytesAux[x - 1] = 0) do
                begin
                  t := t + 2;
                  x := x - 2;
                end;
              end;
          end;
          SetLength(vBytesAux, Length(vBytesAux) - t);
        end;

        if Self.Params[i].IsNull then
          vRALClient.Request.Params.AddParam('N' + StringRAL(i.ToString), 'true', rpkBODY)
        else
          vRALClient.Request.Params.AddParam('N' + StringRAL(i.ToString), 'false', rpkBODY);

        TMemoryStream(vStreamAux).Clear;
        vBinaryWriter.Write(vBytesAux);
        vStreamAux.Position := 0;

        vRALClient.Request.Params.AddParam('P' + StringRAL(i.ToString), vStreamAux, rpkBODY);

        vRALClient.Request.Params.AddParam('F' + StringRAL(i.ToString), RALFieldTypeName(Self.Params[i].DataType), rpkBODY);
      end;

      vRALClient.Request.Params.AddParam('Type', '0', rpkBODY);

      vRALClient.Post(vRALFDConnectionServer + 'Route/Query', OpenRemoteResponse,
                      Self.QueryBehavior);
    except
      on e: Exception do
      begin
        Self.Close;

        vException := ERALException.CreateCopy(e);
      end;
    end;
  finally
    FreeAndNil(vBinaryWriter);
    FreeAndNil(vStreamAux);
    FreeAndNil(vStringStreamAux);
    Finalize(vBytesAux);

    if QueryBehavior = ebSingleThread then
    begin
      if Assigned(vException) then
      begin
        // ownership passes to the RTL on raise, so clear the field first -
        // otherwise the next call would raise an already freed object.
        vRaise := vException;
        vException := nil;
        raise vRaise;
      end;
    end;
  end;
end;

procedure TRALFDQuery.SetOnQueryRemoteFinish(const value: TOnQueryRemoteFinish);
begin
  vOnQueryRemoteFinish := value;
end;

procedure TRALFDQuery.SetRALClient(const value: TRALClient);
begin
  if vRALClient <> nil then
    vRALClient.RemoveFreeNotification(Self);

  vRALClient := value;

  if vRALClient <> nil then
    vRALClient.FreeNotification(Self);
end;

procedure TRALFDQuery.SetRALFDConnectionServer(const value: StringRAL);
begin
  vRALFDConnectionServer := value;
end;

{ TRALFDConnection }

constructor TRALFDConnection.Create(AOwner: TComponent);
begin
  vRALModule := nil;
  inherited;
end;

destructor TRALFDConnection.Destroy;
begin
  FreeAndNil(vRALModule);
  inherited;
end;

procedure TRALFDConnection.CheckSQL(ARequest: TRALRequest; const ASQL: StringRAL);
begin
  RALDBCheckClientSQL(Self, vOnValidateSQL, vAllowAnySQL, ARequest, ASQL);
end;

procedure TRALFDConnection.CheckApplyUpdates(ARequest: TRALRequest; const ASQL: StringRAL);
var
  vAllow: Boolean;
begin
  if Assigned(vOnValidateApplyUpdates) then
  begin
    vAllow := True;
    vOnValidateApplyUpdates(Self, ARequest, ASQL, vAllow);
    if not vAllow then
      raise ERALException.Create(ecDBSQLRejected);
  end
  else if Assigned(vOnValidateSQL) then
    raise ERALException.Create(ecDBSQLRejected, emApplyUpdatesNotValidated);
end;

procedure TRALFDConnection.OnReplyQuery(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vQueryAux, vQueryAux2: TFDQuery;
  vAuxStream: TStream;
  vBinaryReader: TBinaryReader;
  vAuxParamStream: TStream;
  vAuxStringStream: TStream;
  vBytesAux: TArray<Byte>;
  vNeedAddParam: boolean;
  vAuxException: string;
  i: integer;
  vAuxConnClone: TFDConnection;
  vSQL: StringRAL;
  { 0 Open, 1 ApplyUpdates, 2 ExecSQL - see TRALFDQuery }
  vType: StringRAL;
begin
  try
    try
      vQueryAux := nil;
      vQueryAux2 := nil;
      vBinaryReader := nil;
      vAuxStream := nil;
      vAuxStringStream := nil;
      vAuxParamStream := nil;
      vAuxConnClone := nil;
      vAuxException := '';
      vNeedAddParam := true;

      vAuxConnClone := TFDConnection(Self.CloneConnection);
      vAuxStream := TMemoryStream.Create;
      vAuxParamStream := TMemoryStream.Create;
      vBinaryReader := TBinaryReader.Create(vAuxParamStream);
      vAuxStringStream := TStringStream.Create('', TEncoding.UTF8);

      ARequest.ParamByName('SQL').SaveToStream(vAuxStringStream);
      vAuxStringStream.Position := 0;

      { Read once: both queries get the same text, and OnValidateSQL has to see
        it before either of them reaches the database }
      vSQL := StringRAL(TStringStream(vAuxStringStream).DataString);
      vType := StringRAL(ARequest.ParamByName('Type').AsString);
      CheckSQL(ARequest, vSQL);
      if vType = '1' then
        CheckApplyUpdates(ARequest, vSQL);

      { nil owner, not Self: this runs on the server's thread pool and Self is
        the one TRALFDConnection of the datamodule, whose component list is not
        guarded. Both queries are freed in the finally below. }
      vQueryAux := TFDQuery.Create(nil);
      vQueryAux.Connection := vAuxConnClone;
      vQueryAux.SQL.Text := string(vSQL);

      if vType = '1' then
      begin
        vQueryAux2 := TFDQuery.Create(nil);
        vQueryAux2.Connection := vAuxConnClone;
        vQueryAux2.SQL.Text := string(vSQL);
      end;

      if StrToInt(string(ARequest.ParamByName('ParamCount').AsString)) > 0 then
      begin
        if vQueryAux.Params.Count > 0 then
          vNeedAddParam := false;

        for i := 0 to StrToInt(string(ARequest.ParamByName('ParamCount').AsString)) - 1 do
        begin
          TMemoryStream(vAuxParamStream).Clear;
          vAuxParamStream.Position := 0;

          ARequest.ParamByName('P' + StringRAL(i.ToString)).SaveToStream(vAuxParamStream);
          vAuxParamStream.Position := 0;

          vBytesAux := vBinaryReader.ReadBytes(vAuxParamStream.Size);
          vAuxParamStream.Position := 0;
          if vNeedAddParam then
            vQueryAux.Params.Add;

          vQueryAux.Params[i].DataType :=
            RALNameToFieldType(StringRAL(ARequest.ParamByName('F' + StringRAL(i.ToString)).AsString));

          { SetData wants the length in CHARACTERS for string types; the
            buffer arrives in bytes, so a wide string halves it }
          if vQueryAux.Params[i].DataType in [ftWideString, ftFixedWideChar, ftWideMemo] then
            vQueryAux.Params[i].SetData(PByte(vBytesAux), Length(vBytesAux) div SizeOf(WideChar))
          else
            vQueryAux.Params[i].SetData(PByte(vBytesAux), Length(vBytesAux));

          if ARequest.ParamByName('N' + StringRAL(i.ToString)).AsString = 'true' then
            vQueryAux.Params[i].Clear;

          if vType = '1' then
          begin
            if vNeedAddParam then
              vQueryAux2.Params.Add;

            vQueryAux2.Params[i].DataType :=
              RALNameToFieldType(StringRAL(ARequest.ParamByName('F' + StringRAL(i.ToString)).AsString));

            if vQueryAux2.Params[i].DataType in [ftWideString, ftFixedWideChar, ftWideMemo] then
              vQueryAux2.Params[i].SetData(PByte(vBytesAux), Length(vBytesAux) div SizeOf(WideChar))
            else
              vQueryAux2.Params[i].SetData(PByte(vBytesAux), Length(vBytesAux));

            if ARequest.ParamByName('N' + StringRAL(i.ToString)).AsString = 'true' then
              vQueryAux2.Params[i].Clear;
          end;
        end;
      end;

      if Assigned(vOnQueryError) then
        vQueryAux.OnError := vOnQueryError;

      if Assigned(vOnQueryAfterOpen) then
        vQueryAux.AfterOpen := vOnQueryAfterOpen;

      if vType = '1' then
      begin
        vQueryAux.Close;
        vQueryAux.CachedUpdates := true;

        vQueryAux2.Close;
        vQueryAux2.CachedUpdates := true;

        vQueryAux.Open;

        TMemoryStream(vAuxStream).Clear;

        ARequest.ParamByName('Stream').SaveToStream(vAuxStream);
        vAuxStream.Position := 0;

        vQueryAux2.LoadFromStream(vAuxStream);

        vQueryAux.MergeDataSet(vQueryAux2, dmDeltaMerge);

        if vQueryAux.ApplyUpdates > 0 then
        begin
          vQueryAux.FilterChanges := [rtModified, rtInserted, rtDeleted, rtHasErrors];

          vQueryAux.First;

          while not(vQueryAux.Eof) do
          begin
            if Assigned(vQueryAux.RowError) then
            begin
              vAuxException := vQueryAux.RowError.Message;

              AResponse.Params.AddParam('AffectedRows', '0', rpkBODY);

              vQueryAux.CancelUpdates;

              vQueryAux.CachedUpdates := false;

              raise ERALException.Create(vAuxException);
            end;

            vQueryAux.Next;
          end;
        end;

        AResponse.Params.AddParam('AffectedRows',
          StringRAL(vQueryAux2.Delta.DataView.Rows.Count.ToString), rpkBODY);
      end
      else if vType = '0' then
      begin
        vQueryAux.Open;

        vQueryAux.SaveToStream(vAuxStream, TFDStorageFormat.sfBinary);
        vAuxStream.Position := 0;

        { handed over, not copied: AddParam held the result twice }
        AResponse.Params.AddParam('Stream', TStream(nil), rpkBODY).AdoptStream(vAuxStream);
        vAuxStream := nil;

        AResponse.Params.AddParam('AffectedRows',
          StringRAL(vQueryAux.RowsAffected.ToString), rpkBODY);

        vQueryAux.Close;
      end
      else if vType = '2' then
      begin
        vQueryAux.ExecSQL;

        AResponse.Params.AddParam('AffectedRows',
          StringRAL(vQueryAux.RowsAffected.ToString), rpkBODY);

        vQueryAux.Close;
      end
      else
      begin
        AResponse.StatusCode := 501;
        raise ERALException.Create(emTypeNotImplemented);
      end;

      AResponse.StatusCode := HTTP_OK;
    except
      on e: Exception do
      begin
        { a 501 says which request type is missing and a 403 why a statement
          was refused, RAL's own words; a 500 is the driver's, which names
          tables and quotes SQL - hidden with the server's HideErrorDetails,
          as every 500 of the server is }
        if RALDBSQLRefused(e) then
        begin
          AResponse.StatusCode := HTTP_Forbidden;
          AResponse.ResponseText := StringRAL(e.Message);
        end
        else if AResponse.StatusCode <> HTTP_NotImplemented then
        begin
          AResponse.StatusCode := HTTP_InternalError;
          if vRALServer <> nil then
            AResponse.ResponseText := vRALServer.ErrorText(e)
          else
            AResponse.ResponseText := StringRAL(e.Message);
        end
        else
          AResponse.ResponseText := StringRAL(e.Message);
      end;
    end
  finally
    FreeAndNil(vQueryAux);
    FreeAndNil(vQueryAux2);
    FreeAndNil(vAuxStream);
    FreeAndNil(vBinaryReader);
    FreeAndNil(vAuxStringStream);
    FreeAndNil(vAuxParamStream);
    FreeAndNil(vAuxConnClone);
    Finalize(vAuxException);
    Finalize(vBytesAux);
  end;
end;

procedure TRALFDConnection.SetDriverName(const value: StringRAL);
begin
  TFDConnection(Self).DriverName := string(value);
end;

procedure TRALFDConnection.SetOnQueryAfterOpen(const value: TOnQueryAfterOpen);
begin
  vOnQueryAfterOpen := value;
end;

procedure TRALFDConnection.SetOnQueryError(const value: TOnQueryError);
begin
  vOnQueryError := value;
end;

procedure TRALFDConnection.SetRALServer(const value: TRALServer);
begin
  vRALServer := value;

  { the component's own state: a form at design time marks every component on
    it csDesigning, and a connection created in code has a nil owner }
  if not(csDesigning in ComponentState) then
  begin
    if not(Assigned(vRALServer)) then
      raise ERALException.Create(emInvalidServer);

    FreeAndNil(vRALModule);

    { A plain TRALModuleRoutes, not a TRALWebModule: this needs one route and
      nothing else. TRALWebModule also registers a default route that skips
      authentication and serves files, falling back to the executable's own
      directory when DocumentRoot is empty - which it is here, since the
      module is created internally and never configured }
    vRALModule := TRALModuleRoutes.Create(Self);
    vRALModule.Server := vRALServer;

    vRALModule.CreateRoute(StringRAL(Self.Name) + 'Route/Query', OnReplyQuery);
  end;

end;

{ Register Components }

procedure Register;
begin
  RegisterComponents(cRALTabDAO, [TRALFDQuery, TRALFDConnection]);
end;

end.
