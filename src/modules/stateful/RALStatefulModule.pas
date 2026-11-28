{ Resources with state: routes written as methods of a class (TRALStatefulResource)
  whose instance lives for the server, one user session or one request (Lifetime).
  Calls to one instance run one at a time, so its fields need no lock. }
unit RALStatefulModule;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALExceptions, RALTools, RALServer, RALRoutes, RALRequest,
  RALResponse, RALParams;

type
  TRALStatefulModule = class;
  TRALStatefulHolder = class;

  /// How long an instance of the resource lives.
  TRALModuleLifetime = (
    /// One instance for every request, made when the server starts.
    mlShared,
    { One instance per user session (a cookie), freed SessionTimeout seconds after
      the session's last request. A request without a session runs on an instance
      of its own, freed when it ends, unless its handler calls StartSession: a
      visitor who never asks for a session leaves nothing behind. }
    mlPerSession,
    /// A new instance for each request, freed when it ends.
    mlPerRequest
  );

  { The base of a resource: declare its routes in DefineRoutes with Route, write the
    handlers as methods, keep state in fields. }
  TRALStatefulResource = class(TComponent)
  private
    /// What the module keeps of this instance; nil for the one DefineRoutes runs on.
    FHolder: TRALStatefulHolder;
    FModule: TRALStatefulModule;
    FSessionId: StringRAL;
  protected
    { Declares the routes of the resource with Route; called on a first instance when
      the server starts. }
    procedure DefineRoutes; virtual; abstract;
    { A route of the resource: APath under the module's Domain, answered by AHandler,
      a method of this class (the module calls it on the instance of the request). }
    procedure Route(const APath: StringRAL; AHandler: TRALOnReply;
      const ADescription: StringRAL = '');
  public
    { Makes this instance the session of its user (mlPerSession), from one of its
      handlers: the module keeps it, gives it a SessionId and sends the cookie with
      this answer - call it before the first Send of a stream. True when the
      instance is a session, already or now; False at MaxSessions (no session is
      dropped to make room: the instance lives for this request only), while the
      server stops, outside a handler and for the other Lifetimes. }
    function StartSession: Boolean;

    /// The module that made it.
    property Module: TRALStatefulModule read FModule;
    /// The session it belongs to (mlPerSession, once StartSession made it one); '' otherwise.
    property SessionId: StringRAL read FSessionId;
  end;

  /// A class of resource.
  TRALStatefulResourceClass = class of TRALStatefulResource;

  /// An instance was made (AResource) or is about to be freed.
  TRALStatefulResourceEvent = procedure(Sender: TObject;
    AResource: TRALStatefulResource) of object;

  /// One instance and what the module knows about it.
  TRALStatefulHolder = class
  public
    { The module keeps it no more - an instance of one request, or one the server
      stopped under while a call ran on it: the last Release frees it. }
    Dead: Boolean;
    /// When it was last used (ms tick).
    LastUse: Int64;
    /// Serializes the calls to the instance.
    Lock: TCriticalSection;
    /// The instance.
    Resource: TRALStatefulResource;
    /// The answer of the call running on it, which StartSession sends the cookie with.
    Response: TRALResponse;
    /// Calls running or waiting on it; it is never freed while above 0.
    Users: Integer;

    /// Holds AResource (it owns it).
    constructor Create(AResource: TRALStatefulResource);
    destructor Destroy; override;
  end;

  /// One route of the resource: which method answers it.
  TRALStatefulRoute = class
  private
    /// The method's code; the instance is the request's.
    FCode: Pointer;
    /// The module.
    FModule: TRALStatefulModule;
    /// The route made on the module.
    FRoute: TRALRoute;
  public
    /// Runs the method on the instance of ARequest.
    procedure Handle(ARequest: TRALRequest; AResponse: TRALResponse);
  end;

  { The module. Set ResourceClass to a class made known with RALRegisterResource and
    choose Lifetime; the routes of the class appear under Domain when the server starts. }
  TRALStatefulModule = class(TRALModuleRoutes)
  private
    FCookieName: StringRAL;
    /// Whether DefineRoutes is running (Route adds routes then).
    FDefining: Boolean;
    /// Instances by session id; the objects are TRALStatefulHolder.
    FHolders: TStringList;
    /// When the expired sessions were last looked for (ms tick).
    FLastSweep: Int64;
    FLifetime: TRALModuleLifetime;
    /// Guards the holders.
    FLock: TCriticalSection;
    FMaxSessions: Integer;
    FOnCreateResource: TRALStatefulResourceEvent;
    FOnFreeResource: TRALStatefulResourceEvent;
    FResourceClass: string;
    /// The routes made from the resource.
    FResourceRoutes: TList;
    FSessionTimeout: Integer;
    /// The instance of mlShared.
    FShared: TRALStatefulHolder;
    { The server stopped (Shutdown): no call takes an instance until it starts
      again. Guarded by FLock. }
    FStopping: Boolean;

    { Takes the holder of ARequest (a user counted on it): its session's, or a
      new one for this request only (Dead); nil while the server stops. }
    function Acquire(ARequest: TRALRequest): TRALStatefulHolder;
    /// Adds a route for the method ACode at APath.
    procedure AddResourceRoute(const APath: StringRAL; ACode: Pointer;
      const ADescription: StringRAL);
    /// Frees AHolder and its instance (OnFreeResource first).
    procedure FreeHolder(AHolder: TRALStatefulHolder);
    /// Frees every holder of AList (nil: none) and the list, with no lock held.
    procedure FreeHolders(AList: TList);
    { Makes the instance of AHolder, running a call that came without a session,
      a session - see TRALStatefulResource.StartSession. }
    function KeepHolder(AHolder: TRALStatefulHolder): Boolean;
    /// A holder of a new instance, kept by nobody (Dead), with its caller counted.
    function NewHolder: TRALStatefulHolder;
    /// A new instance of ResourceClass.
    function NewResource(const ASessionId: StringRAL): TRALStatefulResource;
    /// A new session id: 32 hex digits from the system's random source.
    function NewSessionId: StringRAL;
    /// Gives back a holder Acquire took; frees it when it is Dead and its last.
    procedure Release(AHolder: TRALStatefulHolder);
    /// Frees the routes made from the resource.
    procedure RemoveResourceRoutes;
    /// Sends the session cookie.
    procedure SendCookie(AResponse: TRALResponse; const AId: StringRAL);
    { Lets the sessions and the shared instance go: those no call runs on are
      freed, the others when their last call ends. The routes stay until the
      server starts again (or the module goes): a call may still be in one. }
    procedure Shutdown;
    { The sessions idle longer than SessionTimeout, taken out of FHolders at most
      once a second, for the caller to free with FreeHolders once it leaves the
      lock; nil when none. Under the lock. }
    function Sweep(ANow: Int64): TList;
  protected
    procedure ServerActivating; override;
    procedure ServerDeactivating; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Sessions alive now (mlPerSession).
    function SessionCount: Integer;
  published
    /// The cookie of the session (mlPerSession).
    property CookieName: StringRAL read FCookieName write FCookieName;
    /// How long an instance lives.
    property Lifetime: TRALModuleLifetime read FLifetime write FLifetime default mlPerSession;
    { Most sessions alive at once (mlPerSession): past it StartSession answers
      False and the instance lives for its request only. No session is dropped to
      make room for a new one, so whoever has one keeps it. 10000 by default;
      0 = no limit. }
    property MaxSessions: Integer read FMaxSessions write FMaxSessions default 10000;
    /// An instance was made (and is about to answer its first request).
    property OnCreateResource: TRALStatefulResourceEvent read FOnCreateResource
      write FOnCreateResource;
    { An instance is about to be freed (its session expired, its request ended
      without one, or the server stopped). }
    property OnFreeResource: TRALStatefulResourceEvent read FOnFreeResource
      write FOnFreeResource;
    /// The class of the resource, by name (made known with RALRegisterResource).
    property ResourceClass: string read FResourceClass write FResourceClass;
    /// Seconds a session lives after its last request (mlPerSession).
    property SessionTimeout: Integer read FSessionTimeout write FSessionTimeout default 1200;
  end;

{ Makes AClass known by its name to TRALStatefulModule.ResourceClass; call it in the
  initialization section of the unit that declares it. }
procedure RALRegisterResource(AClass: TRALStatefulResourceClass);
/// The registered class named AName, nil when none.
function RALFindResource(const AName: string): TRALStatefulResourceClass;

implementation

const
  /// The default cookie name.
  cDefaultCookie = 'ralres';

var
  /// The registered classes by name.
  GClasses: TStringList = nil;
  /// Guards GClasses.
  GClassLock: TCriticalSection = nil;

procedure RALRegisterResource(AClass: TRALStatefulResourceClass);
var
  vIdx: Integer;
begin
  GClassLock.Enter;
  try
    vIdx := GClasses.IndexOf(AClass.ClassName);
    if vIdx < 0 then
      GClasses.AddObject(AClass.ClassName, TObject(AClass))
    else
      GClasses.Objects[vIdx] := TObject(AClass);
  finally
    GClassLock.Leave;
  end;
end;

function RALFindResource(const AName: string): TRALStatefulResourceClass;
var
  vIdx: Integer;
begin
  Result := nil;
  GClassLock.Enter;
  try
    vIdx := GClasses.IndexOf(Trim(AName));
    if vIdx >= 0 then
      Result := TRALStatefulResourceClass(GClasses.Objects[vIdx]);
  finally
    GClassLock.Leave;
  end;
end;

{ TRALStatefulResource }

procedure TRALStatefulResource.Route(const APath: StringRAL; AHandler: TRALOnReply;
  const ADescription: StringRAL);
begin
  if (FModule = nil) or not FModule.FDefining then
    raise ERALException.CreateFmt(emStatefulRouteOutside, [ClassName]);
  if TMethod(AHandler).Data <> Pointer(Self) then
    raise ERALException.CreateFmt(emStatefulForeignHandler, [ClassName, string(APath)]);
  FModule.AddResourceRoute(APath, TMethod(AHandler).Code, ADescription);
end;

function TRALStatefulResource.StartSession: Boolean;
begin
  Result := (FModule <> nil) and (FHolder <> nil) and FModule.KeepHolder(FHolder);
end;

{ TRALStatefulHolder }

constructor TRALStatefulHolder.Create(AResource: TRALStatefulResource);
begin
  inherited Create;
  Lock := TCriticalSection.Create;
  Resource := AResource;
  if AResource <> nil then
    AResource.FHolder := Self;
  LastUse := RALTickMicro div 1000;
end;

destructor TRALStatefulHolder.Destroy;
begin
  FreeAndNil(Resource);
  FreeAndNil(Lock);
  inherited Destroy;
end;

{ TRALStatefulRoute }

procedure TRALStatefulRoute.Handle(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vHolder: TRALStatefulHolder;
  vMethod: TMethod;
begin
  vHolder := FModule.Acquire(ARequest);
  if vHolder = nil then
  begin
    // the server is stopping: its instances are going
    AResponse.AnswerError(HTTP_ServiceUnavailable);
    Exit;
  end;
  try
    vHolder.Lock.Enter;
    try
      vHolder.Response := AResponse;
      vMethod.Code := FCode;
      vMethod.Data := vHolder.Resource;
      TRALOnReply(vMethod)(ARequest, AResponse);
    finally
      vHolder.Response := nil;
      vHolder.Lock.Leave;
    end;
  finally
    FModule.Release(vHolder);
  end;
end;

{ TRALStatefulModule }

function TRALStatefulModule.Acquire(ARequest: TRALRequest): TRALStatefulHolder;
var
  vId: StringRAL;
  vIdx: Integer;
  vNow: Int64;
  vGone: TList;
begin
  Result := nil;
  case FLifetime of
    mlShared:
    begin
      FLock.Enter;
      try
        Result := FShared;
        if Result <> nil then
          Inc(Result.Users);
      finally
        FLock.Leave;
      end;
    end;
    mlPerRequest:
      Result := NewHolder;
  else
    vId := ARequest.Params.GetKind[FCookieName, rpkCOOKIE].AsString;
    vNow := RALTickMicro div 1000;
    vGone := nil;
    FLock.Enter;
    try
      if FStopping then
        Exit;
      vGone := Sweep(vNow);
      vIdx := -1;
      if vId <> '' then
        vIdx := FHolders.IndexOf(string(vId));
      if vIdx >= 0 then
      begin
        Result := TRALStatefulHolder(FHolders.Objects[vIdx]);
        Inc(Result.Users);
        Result.LastUse := vNow;
      end;
    finally
      FLock.Leave;
    end;
    FreeHolders(vGone);
    { no session, or one the module does not know (expired, forged): an instance
      for this request alone, which becomes a session only if its handler asks
      (StartSession) - anybody can send requests without a cookie, and none of
      them may cost a session, nor push out one that is alive }
    if Result = nil then
      Result := NewHolder;
  end;
end;

procedure TRALStatefulModule.AddResourceRoute(const APath: StringRAL; ACode: Pointer;
  const ADescription: StringRAL);
var
  vRoute: TRALStatefulRoute;
begin
  vRoute := TRALStatefulRoute.Create;
  vRoute.FModule := Self;
  vRoute.FCode := ACode;
  vRoute.FRoute := CreateRoute(APath, vRoute.Handle, ADescription);
  FResourceRoutes.Add(vRoute);
end;

constructor TRALStatefulModule.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCookieName := cDefaultCookie;
  FHolders := TStringList.Create;
  FHolders.Sorted := True;
  FLifetime := mlPerSession;
  FLock := TCriticalSection.Create;
  FMaxSessions := 10000;
  FResourceRoutes := TList.Create;
  FSessionTimeout := 1200;
end;

destructor TRALStatefulModule.Destroy;
begin
  Shutdown;
  RemoveResourceRoutes;
  FreeAndNil(FResourceRoutes);
  FreeAndNil(FHolders);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALStatefulModule.FreeHolder(AHolder: TRALStatefulHolder);
begin
  if Assigned(FOnFreeResource) and (AHolder.Resource <> nil) then
  try
    FOnFreeResource(Self, AHolder.Resource);
  except
    // the instance goes anyway
  end;
  AHolder.Free;
end;

procedure TRALStatefulModule.FreeHolders(AList: TList);
var
  vIdx: Integer;
begin
  if AList = nil then
    Exit;
  try
    for vIdx := 0 to AList.Count - 1 do
      FreeHolder(TRALStatefulHolder(AList[vIdx]));
  finally
    AList.Free;
  end;
end;

function TRALStatefulModule.KeepHolder(AHolder: TRALStatefulHolder): Boolean;
var
  vId: StringRAL;
  vGone: TList;
begin
  Result := AHolder.Resource.FSessionId <> '';
  // a session already, or not one that can become one: no call to answer the cookie with
  if Result or (FLifetime <> mlPerSession) or (AHolder.Response = nil) then
    Exit;
  vGone := nil;
  FLock.Enter;
  try
    if not FStopping then
    begin
      vGone := Sweep(RALTickMicro div 1000);
      // at the limit nobody is pushed out for a newcomer
      Result := (FMaxSessions <= 0) or (FHolders.Count < FMaxSessions);
      if Result then
      begin
        repeat
          vId := NewSessionId;
        until FHolders.IndexOf(string(vId)) < 0;
        AHolder.Resource.FSessionId := vId;
        AHolder.Dead := False;
        FHolders.AddObject(string(vId), AHolder);
      end;
    end;
  finally
    FLock.Leave;
  end;
  FreeHolders(vGone);
  if Result then
    SendCookie(AHolder.Response, vId);
end;

function TRALStatefulModule.NewHolder: TRALStatefulHolder;
begin
  Result := TRALStatefulHolder.Create(NewResource(''));
  Result.Dead := True;
  Result.Users := 1;
end;

function TRALStatefulModule.NewResource(const ASessionId: StringRAL): TRALStatefulResource;
var
  vClass: TRALStatefulResourceClass;
begin
  vClass := RALFindResource(FResourceClass);
  if vClass = nil then
    raise ERALException.CreateFmt(emStatefulUnknownClass, [FResourceClass]);
  Result := vClass.Create(nil);
  Result.FModule := Self;
  Result.FSessionId := ASessionId;
  if Assigned(FOnCreateResource) then
    FOnCreateResource(Self, Result);
end;

function TRALStatefulModule.NewSessionId: StringRAL;
var
  vBytes: TBytes;
  vIdx: Integer;
begin
  vBytes := RandomBytes(16);
  Result := '';
  for vIdx := 0 to High(vBytes) do
    Result := Result + StringRAL(IntToHex(vBytes[vIdx], 2));
end;

procedure TRALStatefulModule.Release(AHolder: TRALStatefulHolder);
var
  vFree: Boolean;
begin
  // an instance of one request is nobody else's: no lock
  if FLifetime = mlPerRequest then
  begin
    FreeHolder(AHolder);
    Exit;
  end;
  FLock.Enter;
  try
    Dec(AHolder.Users);
    AHolder.LastUse := RALTickMicro div 1000;
    vFree := AHolder.Dead and (AHolder.Users = 0);
  finally
    FLock.Leave;
  end;
  if vFree then
    FreeHolder(AHolder);
end;

procedure TRALStatefulModule.RemoveResourceRoutes;
var
  vIdx: Integer;
begin
  for vIdx := FResourceRoutes.Count - 1 downto 0 do
  begin
    TRALStatefulRoute(FResourceRoutes[vIdx]).FRoute.Free;
    TRALStatefulRoute(FResourceRoutes[vIdx]).Free;
  end;
  FResourceRoutes.Clear;
end;

procedure TRALStatefulModule.SendCookie(AResponse: TRALResponse; const AId: StringRAL);
var
  vCookie: TRALCookie;
begin
  Finalize(vCookie);
  FillChar(vCookie, SizeOf(vCookie), 0);
  vCookie.Name := FCookieName;
  vCookie.Value := AId;
  vCookie.Path := '/';
  vCookie.HttpOnly := True;
  vCookie.SessionOnly := True;
  vCookie.Secure := (Server <> nil) and Server.SSLEnabled;
  vCookie.SameSite := cssLax;
  AResponse.AddCookie(vCookie);
end;

procedure TRALStatefulModule.ServerActivating;
var
  vFirst: TRALStatefulResource;
begin
  inherited ServerActivating;
  // running already
  if (FResourceRoutes.Count > 0) and not FStopping then
    Exit;
  { the routes of the last run stayed until now - a call could still be in one
    when the server stopped - and are made again: ResourceClass may have changed.
    No request runs here yet }
  RemoveResourceRoutes;
  vFirst := NewResource('');
  FDefining := True;
  try
    vFirst.DefineRoutes;
  finally
    FDefining := False;
  end;
  FLock.Enter;
  try
    if FLifetime = mlShared then
    begin
      FShared := TRALStatefulHolder.Create(vFirst);
      vFirst := nil;
    end;
    FStopping := False;
  finally
    FLock.Leave;
  end;
  if vFirst <> nil then
  begin
    if Assigned(FOnFreeResource) then
      FOnFreeResource(Self, vFirst);
    vFirst.Free;
  end;
end;

procedure TRALStatefulModule.ServerDeactivating;
begin
  Shutdown;
  inherited ServerDeactivating;
end;

procedure TRALStatefulModule.Shutdown;
var
  vIdx: Integer;
  vGone: TList;

  { a holder no call runs on goes now; one in use is freed by its last Release }
  procedure Retire(AHolder: TRALStatefulHolder);
  begin
    if AHolder.Users = 0 then
      vGone.Add(AHolder)
    else
      AHolder.Dead := True;
  end;

begin
  if FLock = nil then
    Exit;
  vGone := TList.Create;
  FLock.Enter;
  try
    FStopping := True;
    for vIdx := 0 to FHolders.Count - 1 do
      Retire(TRALStatefulHolder(FHolders.Objects[vIdx]));
    FHolders.Clear;
    if FShared <> nil then
      Retire(FShared);
    FShared := nil;
  finally
    FLock.Leave;
  end;
  FreeHolders(vGone);
end;

function TRALStatefulModule.SessionCount: Integer;
begin
  FLock.Enter;
  try
    Result := FHolders.Count;
  finally
    FLock.Leave;
  end;
end;

function TRALStatefulModule.Sweep(ANow: Int64): TList;
var
  vIdx: Integer;
  vHolder: TRALStatefulHolder;
begin
  Result := nil;
  if ANow - FLastSweep < 1000 then
    Exit;
  FLastSweep := ANow;
  for vIdx := FHolders.Count - 1 downto 0 do
  begin
    vHolder := TRALStatefulHolder(FHolders.Objects[vIdx]);
    if (vHolder.Users = 0) and (ANow - vHolder.LastUse >= Int64(FSessionTimeout) * 1000) then
    begin
      if Result = nil then
        Result := TList.Create;
      Result.Add(vHolder);
      FHolders.Delete(vIdx);
    end;
  end;
end;

initialization
  GClasses := TStringList.Create;
  GClasses.Sorted := True;
  GClasses.CaseSensitive := False;
  GClassLock := TCriticalSection.Create;

finalization
  FreeAndNil(GClassLock);
  FreeAndNil(GClasses);

end.
