/// Unit for the server side database connection pool
unit RALDBPool;

interface

uses
  Classes, SysUtils, DateUtils, SyncObjs, DB,
  RALExceptions, RALErrorCodes, RALTypes, RALConsts, RALThreadSafe, RALDBBase, RALRequest,
  RALResponse;

const
  { Upper bound, in milliseconds, of one wait for a free connection. Release
    wakes a waiter through an event, so this is only the fallback re-check for
    the signal that two releases in a row collapse into one }
  cRALPoolWaitStep = 100;

type
  { Action taken when every connection is busy and the wait timeout expires.
    peRaiseError raises ERALDBPoolTimeout, answered as HTTP 429 by TRALDBModule.
    peOverflow creates a temporary connection, discarded as soon as it is released }
  TRALDBPoolExhausted = (peRaiseError, peOverflow);

  /// Raised when the pool cannot deliver a connection within WaitTimeout
  ERALDBPoolTimeout = class(ERALException);

  /// Configuration of a TRALDBConnectionPool, published by TRALDBModule
  TRALDBPoolOptions = class(TPersistent)
  private
    FEnabled: boolean;
    FIdleTimeout: IntegerRAL;
    FMaxLifetime: IntegerRAL;
    FMaxOverflow: IntegerRAL;
    FMaxSize: IntegerRAL;
    FMaxUses: IntegerRAL;
    FMinSize: IntegerRAL;
    FOnExhausted: TRALDBPoolExhausted;
    FPrepareOnActivate: boolean;
    FQueueSize: IntegerRAL;
    FResetFullSession: boolean;
    FValidateOnAcquire: boolean;
    FWaitTimeout: IntegerRAL;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    procedure SetMaxSize(const AValue: IntegerRAL);
    procedure SetMinSize(const AValue: IntegerRAL);
  public
    constructor Create;
  published
    /// Turns pooling on. When false the module keeps creating one connection per request
    property Enabled: boolean read FEnabled write FEnabled default False;
    { Milliseconds an idle connection is kept before being closed. The pool never
      shrinks below MinSize. Zero keeps idle connections forever }
    property IdleTimeout: IntegerRAL read FIdleTimeout write FIdleTimeout default 300000;
    { Milliseconds a connection may live before being recycled on release.
      Zero disables recycling by age }
    property MaxLifetime: IntegerRAL read FMaxLifetime write FMaxLifetime default 0;
    { Maximum simultaneous temporary connections created when OnExhausted is
      peOverflow. Zero means no limit }
    property MaxOverflow: IntegerRAL read FMaxOverflow write FMaxOverflow default 0;
    /// Maximum number of pooled connections
    property MaxSize: IntegerRAL read FMaxSize write SetMaxSize default 10;
    { How many times a connection may be handed out before being recycled on
      release. Zero disables recycling by usage }
    property MaxUses: IntegerRAL read FMaxUses write FMaxUses default 0;
    /// Number of connections the pool keeps open once created
    property MinSize: IntegerRAL read FMinSize write SetMinSize default 0;
    /// What to do when the pool is exhausted and WaitTimeout expires
    property OnExhausted: TRALDBPoolExhausted read FOnExhausted write FOnExhausted
                          default peRaiseError;
    { Opens MinSize connections (Prepare) when the server the module is linked
      to starts, instead of on the first requests. A connection that fails to
      open keeps the server stopped, with the database's message }
    property PrepareOnActivate: boolean read FPrepareOnActivate
                                write FPrepareOnActivate default False;
    { Maximum number of requests allowed to wait for a connection. Further requests
      fail immediately instead of waiting. Zero means no limit }
    property QueueSize: IntegerRAL read FQueueSize write FQueueSize default 0;
    { Undoes the whole session of a connection when a request gives it back,
      not only what it left pending (TRALDBBase.ResetFullSession): settings,
      roles, temporary tables, session variables. Costs a round trip or two per
      request on PostgreSQL and Firebird, a reconnection on MySQL; off by default }
    property ResetFullSession: boolean read FResetFullSession write FResetFullSession
                               default DEFAULTDBRESETFULLSESSION;
    { Runs a lightweight query before handing a connection to the request, so a
      connection dropped by the server does not break it. Costs one round trip }
    property ValidateOnAcquire: boolean read FValidateOnAcquire
                                write FValidateOnAcquire default False;
    /// Milliseconds a request waits for a free connection
    property WaitTimeout: IntegerRAL read FWaitTimeout write FWaitTimeout default 5000;
  end;

  /// Single connection held by the pool, along with its usage bookkeeping
  TRALDBPoolItem = class
  private
    FCreatedAt: TDateTime;
    FDatabase: TRALDBBase;
    FInUse: boolean;
    FLastUsed: TDateTime;
    FOverflow: boolean;
    FUseCount: Int64RAL;
  public
    /// Wraps ADatabase, owned by the item.
    constructor Create(ADatabase: TRALDBBase);
    destructor Destroy; override;

    /// When the connection was created.
    property CreatedAt: TDateTime read FCreatedAt;
    /// The driver.
    property Database: TRALDBBase read FDatabase;
    /// Whether a request holds the connection.
    property InUse: boolean read FInUse;
    /// When the connection was last released.
    property LastUsed: TDateTime read FLastUsed;
    /// Whether the connection is a temporary one of peOverflow.
    property Overflow: boolean read FOverflow;
    /// How many times the connection was handed out.
    property UseCount: Int64RAL read FUseCount;
  end;

  /// A component FetchConnection or FetchQuery handed out, until Dismiss.
  TRALDBPoolFetched = class
  private
    FComponent: TComponent;
    FDatabase: TRALDBBase;
    FOwned: boolean;
  public
    /// What the caller got.
    property Component: TComponent read FComponent;
    /// The driver whose connection it uses.
    property Database: TRALDBBase read FDatabase;
    /// Whether Dismiss frees Component (a query; the connection is the driver's).
    property Owned: boolean read FOwned;
  end;

  /// Called by the pool whenever it needs a brand new, already configured driver
  TRALDBOnPoolCreate = function(ASender: TObject): TRALDBBase of object;
  /// Called when a request gave up waiting for a free connection
  TRALDBOnPoolTimeout = procedure(ASender: TObject; ARequest: TRALRequest;
                                  AWaitTime: IntegerRAL) of object;

  { Keeps a set of open TRALDBBase connections and hands them out one request at a
    time, so the driver does not have to connect and disconnect on every call.
    Works with any driver registered through RegisterDatabase, since everything it
    needs is declared on TRALDBBase. Code of its own that wants the library's
    components uses FetchConnection or FetchQuery, and gives them back with Dismiss }
  TRALDBConnectionPool = class(TRALThreadSafe)
  private
    /// Items out of the pool and not yet closed - see RemoveItemLocked.
    FDead: TList;
    { auto-reset: set whenever a connection or a slot becomes free, consumed
      by one waiting Acquire. The signal is kept until someone waits, so a
      Release that lands between a waiter's check and its wait is not lost }
    FFreeEvent: TEvent;
    /// What FetchConnection and FetchQuery handed out (TRALDBPoolFetched).
    FFetched: TList;
    /// The connections.
    FItems: TList;
    FOnCreateConnection: TRALDBOnPoolCreate;
    FOnError: TRALDBOnError;
    FOnTimeout: TRALDBOnPoolTimeout;
    FOptions: TRALDBPoolOptions;
    FTotalAcquired: Int64RAL;
    FTotalCreated: Int64RAL;
    FTotalTimeouts: Int64RAL;
    /// Requests waiting for a connection.
    FWaiting: IntegerRAL;
  protected
    /// every routine below marked "locked" expects the caller to hold the lock
    function CountLocked(AOverflow: boolean; AInUseOnly: boolean): IntegerRAL;
    /// Creates a connection item (temporary with AOverflow); the lock is held.
    function CreateItemLocked(AOverflow: boolean): TRALDBPoolItem;
    /// A new driver from OnCreateConnection; raises when it gives none.
    function DoCreateConnection: TRALDBBase;
    /// Sets aside the idle connections past IdleTimeout; the lock is held.
    procedure DropExpiredLocked;
    { What an exhausted pool gives ARequest: a temporary connection (peOverflow) or an
      error. }
    function ExhaustedItem(ARequest: TRALRequest; AWaited: IntegerRAL): TRALDBPoolItem;
    { Hands out a component of ADatabase, kept until Dismiss; nil gives the
      connection back and raises }
    function FetchedFrom(ADatabase: TRALDBBase; AComponent: TComponent;
                         AOwned: boolean): TComponent;
    /// The item of ADatabase, or nil; the lock is held.
    function FindItemLocked(ADatabase: TRALDBBase): TRALDBPoolItem;
    /// Closes what RemoveItemLocked set aside - called WITHOUT the lock.
    procedure FreeDead;
    function GetAvailableCount: IntegerRAL;
    /// A connection nobody holds, or nil; the lock is held.
    function GetFreeItemLocked: TRALDBPoolItem;
    function GetInUseCount: IntegerRAL;
    function GetOverflowCount: IntegerRAL;
    function GetPooledCount: IntegerRAL;
    function GetWaitingCount: IntegerRAL;
    /// Whether AItem passed MaxUses or MaxLifetime; the lock is held.
    function IsExpiredLocked(AItem: TRALDBPoolItem): boolean;
    /// Connects AItem outside the lock and binds it to the request.
    function PrepareItem(AItem: TRALDBPoolItem; ARequest: TRALRequest;
                         AResponse: TRALResponse): TRALDBBase;
    /// Takes AItem out of the pool; the lock is held.
    procedure RemoveItemLocked(AItem: TRALDBPoolItem);
    /// wakes one waiting Acquire; call it after a connection or a slot is freed
    procedure SignalFree;
  public
    constructor Create; override;
    destructor Destroy; override;

    { Returns a connection ready to be used. When pooling is disabled it
      creates a new driver }
    function Acquire(ARequest: TRALRequest; AResponse: TRALResponse): TRALDBBase;
    /// Closes and destroys every connection that is not in use
    procedure Clear;
    { Gives back what FetchConnection or FetchQuery handed out: a query is closed
      and freed here, and the connection goes back to the pool, with what it left
      uncommitted undone (on sqldb, all that ran on the connection's transaction
      without a Commit; a query of FetchQuery commits each ExecSQL by itself).
      nil does nothing; an object that was not fetched, or was already dismissed,
      raises and is not touched. Never free what was fetched, nor use it after }
    procedure Dismiss(AObject: TObject);
    { The connection component of the library (TFDConnection, TZConnection,
      TSQLConnector: cast it), already connected and reserved for the caller
      until Dismiss. It belongs to the pool: never free it }
    function FetchConnection(ARequest: TRALRequest = nil;
                             AResponse: TRALResponse = nil): TComponent;
    { A new query of the library (TFDQuery, TZQuery, TSQLQuery: cast it) on a
      connection already open, reserved for the caller until Dismiss, which
      frees the query }
    function FetchQuery(ARequest: TRALRequest = nil;
                        AResponse: TRALResponse = nil): TDataSet;
    { Opens MinSize connections up front. Call it once the server is up so the
      first requests do not pay for connecting }
    procedure Prepare;
    { Gives a connection back. Connections that did not come from the pool, pooled
      ones that expired and, with ABroken, one whose session state is unknown (a
      statement that undoes what the request set failed) are destroyed here }
    procedure Release(ADatabase: TRALDBBase; ABroken: boolean = False);

    /// connections free to be handed out right now
    property AvailableCount: IntegerRAL read GetAvailableCount;
    /// connections currently serving a request
    property InUseCount: IntegerRAL read GetInUseCount;
    /// Creates a driver for a new connection.
    property OnCreateConnection: TRALDBOnPoolCreate read FOnCreateConnection
                                 write FOnCreateConnection;
    /// Fires when a connection fails.
    property OnError: TRALDBOnError read FOnError write FOnError;
    /// Fires when a request gives up waiting for a connection.
    property OnTimeout: TRALDBOnPoolTimeout read FOnTimeout write FOnTimeout;
    /// The limits and behaviour of the pool.
    property Options: TRALDBPoolOptions read FOptions;
    /// temporary connections created past MaxSize
    property OverflowCount: IntegerRAL read GetOverflowCount;
    /// connections held by the pool, overflow aside
    property PooledCount: IntegerRAL read GetPooledCount;
    /// connections handed out since the pool was created
    property TotalAcquired: Int64RAL read FTotalAcquired;
    /// connections opened since the pool was created
    property TotalCreated: Int64RAL read FTotalCreated;
    /// requests that gave up waiting since the pool was created
    property TotalTimeouts: Int64RAL read FTotalTimeouts;
    /// requests waiting for a free connection
    property WaitingCount: IntegerRAL read GetWaitingCount;
  end;

implementation

{ TRALDBPoolOptions }

constructor TRALDBPoolOptions.Create;
begin
  inherited Create;
  FEnabled := False;
  FIdleTimeout := 300000;
  FMaxLifetime := 0;
  FMaxOverflow := 0;
  FMaxSize := 10;
  FMaxUses := 0;
  FMinSize := 0;
  FOnExhausted := peRaiseError;
  FPrepareOnActivate := False;
  FQueueSize := 0;
  FResetFullSession := DEFAULTDBRESETFULLSESSION;
  FValidateOnAcquire := False;
  FWaitTimeout := 5000;
end;

procedure TRALDBPoolOptions.AssignTo(Dest: TPersistent);
begin
  if Dest is TRALDBPoolOptions then
  begin
    TRALDBPoolOptions(Dest).FEnabled := FEnabled;
    TRALDBPoolOptions(Dest).FIdleTimeout := FIdleTimeout;
    TRALDBPoolOptions(Dest).FMaxLifetime := FMaxLifetime;
    TRALDBPoolOptions(Dest).FMaxOverflow := FMaxOverflow;
    TRALDBPoolOptions(Dest).FMaxSize := FMaxSize;
    TRALDBPoolOptions(Dest).FMaxUses := FMaxUses;
    TRALDBPoolOptions(Dest).FMinSize := FMinSize;
    TRALDBPoolOptions(Dest).FOnExhausted := FOnExhausted;
    TRALDBPoolOptions(Dest).FPrepareOnActivate := FPrepareOnActivate;
    TRALDBPoolOptions(Dest).FQueueSize := FQueueSize;
    TRALDBPoolOptions(Dest).FResetFullSession := FResetFullSession;
    TRALDBPoolOptions(Dest).FValidateOnAcquire := FValidateOnAcquire;
    TRALDBPoolOptions(Dest).FWaitTimeout := FWaitTimeout;
  end
  else
  begin
    inherited AssignTo(Dest);
  end;
end;

procedure TRALDBPoolOptions.SetMaxSize(const AValue: IntegerRAL);
begin
  if AValue < 1 then
    FMaxSize := 1
  else
    FMaxSize := AValue;

  if FMinSize > FMaxSize then
    FMinSize := FMaxSize;
end;

procedure TRALDBPoolOptions.SetMinSize(const AValue: IntegerRAL);
begin
  if AValue < 0 then
    FMinSize := 0
  else if AValue > FMaxSize then
    FMinSize := FMaxSize
  else
    FMinSize := AValue;
end;

{ TRALDBPoolItem }

constructor TRALDBPoolItem.Create(ADatabase: TRALDBBase);
begin
  inherited Create;
  FCreatedAt := Now;
  FDatabase := ADatabase;
  FInUse := False;
  FLastUsed := FCreatedAt;
  FOverflow := False;
  FUseCount := 0;
end;

destructor TRALDBPoolItem.Destroy;
begin
  if FDatabase <> nil then
  begin
    try
      FDatabase.Disconnect;
    except
      // a broken connection must not stop the item from being destroyed
    end;
    FreeAndNil(FDatabase);
  end;
  inherited Destroy;
end;

{ TRALDBConnectionPool }

constructor TRALDBConnectionPool.Create;
begin
  inherited Create;
  FItems := TList.Create;
  FOptions := TRALDBPoolOptions.Create;
  FTotalAcquired := 0;
  FTotalCreated := 0;
  FTotalTimeouts := 0;
  FWaiting := 0;
  FDead := TList.Create;
  FFetched := TList.Create;
  { last: it raises in an FPC program without threads (Unix, no cthreads), and
    Destroy then needs the lists }
  FFreeEvent := TEvent.Create(nil, False, False, '');
end;

destructor TRALDBConnectionPool.Destroy;
var
  vInt: IntegerRAL;
  vFetched: TRALDBPoolFetched;
begin
  Lock;
  try
    { fetched and never dismissed: the connection goes with the pool, as one
      still in use does; the query stays with who holds it }
    for vInt := Pred(FFetched.Count) downto 0 do
    begin
      vFetched := TRALDBPoolFetched(FFetched.Items[vInt]);
      if FindItemLocked(vFetched.FDatabase) = nil then
        vFetched.FDatabase.Free;
      vFetched.Free;
    end;
    FFetched.Clear;
    for vInt := Pred(FItems.Count) downto 0 do
      TRALDBPoolItem(FItems.Items[vInt]).Free;
    FItems.Clear;
  finally
    Unlock;
  end;
  FreeDead;

  FreeAndNil(FFetched);
  FreeAndNil(FItems);
  FreeAndNil(FDead);
  FreeAndNil(FOptions);
  FreeAndNil(FFreeEvent);
  inherited Destroy;
end;

procedure TRALDBConnectionPool.SignalFree;
begin
  FFreeEvent.SetEvent;
end;

function TRALDBConnectionPool.CountLocked(AOverflow: boolean;
  AInUseOnly: boolean): IntegerRAL;
var
  vInt: IntegerRAL;
  vItem: TRALDBPoolItem;
begin
  Result := 0;
  for vInt := 0 to Pred(FItems.Count) do
  begin
    vItem := TRALDBPoolItem(FItems.Items[vInt]);
    if vItem.FOverflow <> AOverflow then
      Continue;
    if AInUseOnly and (not vItem.FInUse) then
      Continue;
    Inc(Result);
  end;
end;

function TRALDBConnectionPool.CreateItemLocked(AOverflow: boolean): TRALDBPoolItem;
var
  vDatabase: TRALDBBase;
begin
  vDatabase := DoCreateConnection;

  Result := TRALDBPoolItem.Create(vDatabase);
  Result.FOverflow := AOverflow;
  Result.FInUse := True;

  FItems.Add(Result);
  Inc(FTotalCreated);
end;

procedure TRALDBConnectionPool.DropExpiredLocked;
var
  vInt: IntegerRAL;
  vItem: TRALDBPoolItem;
begin
  if FOptions.IdleTimeout <= 0 then
    Exit;

  for vInt := Pred(FItems.Count) downto 0 do
  begin
    vItem := TRALDBPoolItem(FItems.Items[vInt]);
    if vItem.FInUse or vItem.FOverflow then
      Continue;
    if CountLocked(False, False) <= FOptions.MinSize then
      Break;
    if MilliSecondsBetween(Now, vItem.FLastUsed) >= FOptions.IdleTimeout then
      RemoveItemLocked(vItem);
  end;
end;

function TRALDBConnectionPool.FindItemLocked(ADatabase: TRALDBBase): TRALDBPoolItem;
var
  vInt: IntegerRAL;
  vItem: TRALDBPoolItem;
begin
  Result := nil;
  for vInt := 0 to Pred(FItems.Count) do
  begin
    vItem := TRALDBPoolItem(FItems.Items[vInt]);
    if vItem.FDatabase = ADatabase then
    begin
      Result := vItem;
      Break;
    end;
  end;
end;

function TRALDBConnectionPool.GetFreeItemLocked: TRALDBPoolItem;
var
  vInt: IntegerRAL;
  vItem: TRALDBPoolItem;
begin
  Result := nil;
  for vInt := Pred(FItems.Count) downto 0 do
  begin
    vItem := TRALDBPoolItem(FItems.Items[vInt]);
    if vItem.FInUse then
      Continue;

    // an expired connection is dropped instead of handed out again
    if IsExpiredLocked(vItem) then
    begin
      RemoveItemLocked(vItem);
      Continue;
    end;

    vItem.FInUse := True;
    Result := vItem;
    Break;
  end;
end;

function TRALDBConnectionPool.IsExpiredLocked(AItem: TRALDBPoolItem): boolean;
begin
  Result := ((FOptions.MaxUses > 0) and (AItem.FUseCount >= FOptions.MaxUses)) or
            ((FOptions.MaxLifetime > 0) and
             (MilliSecondsBetween(Now, AItem.FCreatedAt) >= FOptions.MaxLifetime));
end;

procedure TRALDBConnectionPool.RemoveItemLocked(AItem: TRALDBPoolItem);
var
  vPos: IntegerRAL;
begin
  vPos := FItems.IndexOf(AItem);
  if vPos >= 0 then
    FItems.Delete(vPos);

  { set aside, not freed: freeing disconnects, which is network I/O - a
    database that went away makes it wait out a TCP timeout - and every
    Acquire and Release would queue behind the lock. Connecting is kept
    outside it for the same reason. Whoever let the lock go calls FreeDead. }
  FDead.Add(AItem);
end;

procedure TRALDBConnectionPool.FreeDead;
var
  vDead: TList;
  vInt: IntegerRAL;
begin
  { the count read without the lock is a hint, nothing more: an item set
    aside after this look is closed by the next caller }
  if FDead.Count = 0 then
    Exit;

  { copied out, not swapped: FDead stays the same object for the life of the
    pool, so the unlocked look above never reads a list someone freed }
  vDead := TList.Create;
  try
    Lock;
    try
      vDead.Assign(FDead);
      FDead.Clear;
    finally
      Unlock;
    end;

    for vInt := 0 to Pred(vDead.Count) do
      TRALDBPoolItem(vDead.Items[vInt]).Free;
  finally
    vDead.Free;
  end;
end;

function TRALDBConnectionPool.GetAvailableCount: IntegerRAL;
begin
  Lock;
  try
    Result := CountLocked(False, False) - CountLocked(False, True);
  finally
    Unlock;
  end;
end;

function TRALDBConnectionPool.GetInUseCount: IntegerRAL;
begin
  Lock;
  try
    Result := CountLocked(False, True) + CountLocked(True, True);
  finally
    Unlock;
  end;
end;

function TRALDBConnectionPool.GetOverflowCount: IntegerRAL;
begin
  Lock;
  try
    Result := CountLocked(True, False);
  finally
    Unlock;
  end;
end;

function TRALDBConnectionPool.GetPooledCount: IntegerRAL;
begin
  Lock;
  try
    Result := CountLocked(False, False);
  finally
    Unlock;
  end;
end;

function TRALDBConnectionPool.GetWaitingCount: IntegerRAL;
begin
  Lock;
  try
    Result := FWaiting;
  finally
    Unlock;
  end;
end;

function TRALDBConnectionPool.DoCreateConnection: TRALDBBase;
begin
  Result := nil;
  if Assigned(FOnCreateConnection) then
    Result := FOnCreateConnection(Self);

  if Result = nil then
    raise ERALException.Create(ecDBDriverMissing);
end;

function TRALDBConnectionPool.ExhaustedItem(ARequest: TRALRequest;
  AWaited: IntegerRAL): TRALDBPoolItem;
begin
  Result := nil;

  Lock;
  try
    Inc(FTotalTimeouts);

    if FOptions.OnExhausted = peOverflow then
    begin
      if (FOptions.MaxOverflow <= 0) or
         (CountLocked(True, False) < FOptions.MaxOverflow) then
        Result := CreateItemLocked(True);
    end;
  finally
    Unlock;
  end;

  if Assigned(FOnTimeout) then
    FOnTimeout(Self, ARequest, AWaited);

  if Result = nil then
    raise ERALDBPoolTimeout.Create(ecDBPoolTimeout);
end;

function TRALDBConnectionPool.PrepareItem(AItem: TRALDBPoolItem;
  ARequest: TRALRequest; AResponse: TRALResponse): TRALDBBase;
begin
  Result := AItem.FDatabase;
  Result.Request := ARequest;
  Result.Response := AResponse;

  // connecting is done outside the lock, the item is already reserved for us
  try
    { not connected may mean dropped by the server rather than closed - Zeos
      keeps the handle of a dead connection and will not reopen while it is
      there - so it is released before connecting again. Disconnecting what
      is already closed is harmless in every driver }
    if not Result.IsConnected then
      Result.Disconnect
    else if FOptions.ValidateOnAcquire and (not Result.TestConnection) then
      Result.Disconnect;

    Result.Connect;
    // what ResetFullSession puts back, read while no request touched the session
    if FOptions.Enabled and FOptions.ResetFullSession then
      Result.KeepSessionSettings;
  except
    on e: Exception do
    begin
      Lock;
      try
        RemoveItemLocked(AItem);
      finally
        Unlock;
      end;
      FreeDead;
      SignalFree; // the slot is open again: a waiter may create there

      if Assigned(FOnError) then
        FOnError(Self, StringRAL(e.Message), ARequest);
      raise;
    end;
  end;

  Lock;
  try
    Inc(AItem.FUseCount);
    Inc(FTotalAcquired);
    AItem.FLastUsed := Now;
  finally
    Unlock;
  end;
end;

function TRALDBConnectionPool.Acquire(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALDBBase;
var
  vItem: TRALDBPoolItem;
  vStart: TDateTime;
  vWaited: Int64RAL;
  vQueued, vFull: boolean;
begin
  { pooling off keeps the original behaviour: a fresh driver per request, connected
    lazily by the first Open/ExecSQL }
  if not FOptions.Enabled then
  begin
    Result := DoCreateConnection;
    Result.Request := ARequest;
    Result.Response := AResponse;
    Exit;
  end;

  vItem := nil;
  vStart := Now;
  vQueued := False;
  vFull := False;

  try
    repeat
      Lock;
      try
        DropExpiredLocked;

        vItem := GetFreeItemLocked;
        if (vItem = nil) and (CountLocked(False, False) < FOptions.MaxSize) then
          vItem := CreateItemLocked(False);

        if (vItem = nil) and (not vQueued) then
        begin
          // the waiting queue is full, no point in waiting at all
          if (FOptions.QueueSize > 0) and (FWaiting >= FOptions.QueueSize) then
            vFull := True
          else
          begin
            Inc(FWaiting);
            vQueued := True;
          end;
        end;
      finally
        Unlock;
      end;
      FreeDead; // what DropExpiredLocked and GetFreeItemLocked set aside

      if (vItem <> nil) or vFull then
        Break;

      vWaited := MilliSecondsBetween(Now, vStart);
      if vWaited >= FOptions.WaitTimeout then
        Break;

      { sleep until Release (or a freed slot) signals, instead of polling every
        5 ms: a waiter now wakes the moment a connection comes back. The wait is
        capped so a signal swallowed by two back-to-back releases still costs
        at most cRALPoolWaitStep, and never the remaining WaitTimeout }
      if FOptions.WaitTimeout - vWaited < cRALPoolWaitStep then
        FFreeEvent.WaitFor(FOptions.WaitTimeout - vWaited)
      else
        FFreeEvent.WaitFor(cRALPoolWaitStep);
    until False;
  finally
    if vQueued then
    begin
      Lock;
      try
        Dec(FWaiting);
        { pass the wake-up on: this waiter is served (or gave up), and the
          signal it consumed may have covered more than one freed connection }
        if (FWaiting > 0) and (vItem <> nil) then
          SignalFree;
      finally
        Unlock;
      end;
    end;
  end;

  if vItem = nil then
    vItem := ExhaustedItem(ARequest, MilliSecondsBetween(Now, vStart));

  Result := PrepareItem(vItem, ARequest, AResponse);
end;

procedure TRALDBConnectionPool.Release(ADatabase: TRALDBBase; ABroken: boolean);
var
  vItem: TRALDBPoolItem;
  vBroken: boolean;
begin
  if ADatabase = nil then
    Exit;

  { undo whatever the request left behind before anyone else gets this
    connection; a broken one is closed instead, which undoes it all }
  vBroken := ABroken;
  if not vBroken then
    try
      ADatabase.ResetSession;
      // a connection that goes back to the pool (pooling off: it dies below)
      if FOptions.Enabled and FOptions.ResetFullSession then
        ADatabase.ResetFullSession;
    except
      vBroken := True;
    end;

  ADatabase.Request := nil;
  ADatabase.Response := nil;

  Lock;
  try
    vItem := FindItemLocked(ADatabase);
    if vItem <> nil then
    begin
      vItem.FInUse := False;
      vItem.FLastUsed := Now;

      if vBroken or vItem.FOverflow or IsExpiredLocked(vItem) then
        RemoveItemLocked(vItem);
    end;
  finally
    Unlock;
  end;
  FreeDead;

  // connections created with pooling off are not tracked, so they die here
  if vItem = nil then
    ADatabase.Free
  else
    SignalFree; // freed connection, or freed slot: wake one waiter
end;

function TRALDBConnectionPool.FetchedFrom(ADatabase: TRALDBBase;
  AComponent: TComponent; AOwned: boolean): TComponent;
var
  vFetched: TRALDBPoolFetched;
begin
  if AComponent = nil then
    raise ERALException.Create(ecDBPoolNoNative);

  vFetched := TRALDBPoolFetched.Create;
  vFetched.FComponent := AComponent;
  vFetched.FDatabase := ADatabase;
  vFetched.FOwned := AOwned;
  Lock;
  try
    FFetched.Add(vFetched);
  finally
    Unlock;
  end;
  Result := AComponent;
end;

function TRALDBConnectionPool.FetchConnection(ARequest: TRALRequest;
  AResponse: TRALResponse): TComponent;
var
  vDatabase: TRALDBBase;
begin
  vDatabase := Acquire(ARequest, AResponse);
  try
    Result := FetchedFrom(vDatabase, vDatabase.GetNativeConnection, False);
  except
    Release(vDatabase);
    raise;
  end;
end;

function TRALDBConnectionPool.FetchQuery(ARequest: TRALRequest;
  AResponse: TRALResponse): TDataSet;
var
  vDatabase: TRALDBBase;
begin
  vDatabase := Acquire(ARequest, AResponse);
  try
    Result := TDataSet(FetchedFrom(vDatabase, vDatabase.NewNativeQuery, True));
  except
    Release(vDatabase);
    raise;
  end;
end;

procedure TRALDBConnectionPool.Dismiss(AObject: TObject);
var
  vInt: IntegerRAL;
  vFetched: TRALDBPoolFetched;
  vDatabase: TRALDBBase;
  vBroken: boolean;
begin
  if AObject = nil then
    Exit;

  vFetched := nil;
  Lock;
  try
    // compared by address only: an object already dismissed is not read
    for vInt := Pred(FFetched.Count) downto 0 do
      if TRALDBPoolFetched(FFetched.Items[vInt]).FComponent = AObject then
      begin
        vFetched := TRALDBPoolFetched(FFetched.Items[vInt]);
        FFetched.Delete(vInt);
        Break;
      end;
  finally
    Unlock;
  end;

  if vFetched = nil then
    raise ERALException.Create(ecDBPoolNotFetched);

  vBroken := False;
  vDatabase := vFetched.FDatabase;
  try
    if vFetched.FOwned then
      vFetched.FComponent.Free; // closes it first
    vDatabase.Rollback;
  except
    { a cursor or a transaction that does not end (a dead connection) must not
      keep the slot: the pool closes this connection instead }
    vBroken := True;
  end;
  vFetched.Free;
  Release(vDatabase, vBroken);
end;

procedure TRALDBConnectionPool.Clear;
var
  vInt: IntegerRAL;
  vItem: TRALDBPoolItem;
begin
  Lock;
  try
    for vInt := Pred(FItems.Count) downto 0 do
    begin
      vItem := TRALDBPoolItem(FItems.Items[vInt]);
      if not vItem.FInUse then
        RemoveItemLocked(vItem);
    end;
  finally
    Unlock;
  end;
  FreeDead;
end;

procedure TRALDBConnectionPool.Prepare;
var
  vList: TList;
  vInt: IntegerRAL;
  vItem: TRALDBPoolItem;
  vError: StringRAL;
begin
  if not FOptions.Enabled then
    Exit;

  vList := TList.Create;
  try
    Lock;
    try
      // reserved while being created, so no request takes them half open
      while CountLocked(False, False) < FOptions.MinSize do
        vList.Add(CreateItemLocked(False));
    finally
      Unlock;
    end;

    // opening the connections happens outside the lock
    vError := '';
    for vInt := Pred(vList.Count) downto 0 do
    begin
      vItem := TRALDBPoolItem(vList.Items[vInt]);
      try
        vItem.FDatabase.Connect;

        Lock;
        try
          vItem.FInUse := False;
        finally
          Unlock;
        end;
        SignalFree;
      except
        on e: Exception do
        begin
          if vError = '' then
            vError := StringRAL(e.Message);

          Lock;
          try
            RemoveItemLocked(vItem);
          finally
            Unlock;
          end;
          FreeDead;
        end;
      end;
      vList.Delete(vInt);
    end;

    if vError <> '' then
    begin
      if Assigned(FOnError) then
        FOnError(Self, vError, nil);
      raise ERALException.Create(string(vError));
    end;
  finally
    FreeAndNil(vList);
  end;
end;

end.
