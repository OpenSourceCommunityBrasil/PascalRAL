{ The response cache and ETags of routes (TRALResponseCachePlugin): GET and
  HEAD answers of the routes in CacheRoutes are kept for a while and answered
  again without running the route; with DynamicETag every GET answer gets a
  strong ETag and a matching If-None-Match gets 304. }
unit RALResponseCache;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALTools, RALMIMETypes, RALPlugin, RALRequest, RALResponse,
  RALRoutes, RALParams, RALKeyValueStore, RALSHA1, RALHashBase, RALUrlCoder;

const
  /// Priority of the response cache: after authentication, before the routes.
  RALPriorityResponseCache = 150;
  /// Default TRALResponseCachePlugin.MaxEntries.
  RALCacheDefaultMaxEntries = 10000;
  /// Default TRALResponseCachePlugin.MaxCacheSize: 64 MB.
  RALCacheDefaultMaxSize = 67108864;

type
  /// The routes under Path are cached for TTL seconds.
  TRALCacheRoute = class(TCollectionItem)
  private
    FKeyParams: TStrings;
    FPath: StringRAL;
    /// Route split into segments, for the match.
    FPattern: TRALRouteSegments;
    FTTL: IntegerRAL;

    procedure SetKeyParams(const AValue: TStrings);
    procedure SetPath(const AValue: StringRAL);
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetDisplayName: string; override;
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
  published
    { Query params that make the key, one per line; others are left out of it
      (a client cannot fill the cache with ?x=<random>). Empty takes them all:
      list only params the route does not read differently }
    property KeyParams: TStrings read FKeyParams write SetKeyParams;
    /// Paths of the cached routes ('/products', '/api/*/list').
    property Path: StringRAL read FPath write SetPath;
    /// Seconds an answer is kept.
    property TTL: IntegerRAL read FTTL write FTTL default 60;
  end;

  /// The cached routes of a TRALResponseCachePlugin.
  TRALCacheRoutes = class(TOwnedCollection)
  public
    /// Adds the routes under APath, kept ATTL seconds.
    function AddRoute(const APath: StringRAL; ATTL: IntegerRAL): TRALCacheRoute;
  end;

  /// One answer the plugin kept, in the order kept (TRALResponseCachePlugin).
  TRALCacheSlot = record
    /// When it ends, in the store's milliseconds.
    Expires: Int64RAL;
    /// Key in the store.
    Key: StringRAL;
    /// When it was kept: tells it from a later answer under the same key.
    Kept: Int64RAL;
    /// Bytes it takes.
    Size: Int64RAL;
  end;

  /// The answers a TRALResponseCachePlugin kept.
  TRALCacheSlots = array of TRALCacheSlot;

  { Keeps the 200 answers of GET and HEAD to CacheRoutes in Store and answers them
    from there (X-Cache: HIT, Age) until their TTL ends. The key is the scheme,
    the host, the path, the query (each name and value encoded, sorted by name)
    and the headers in VaryHeaders. What this process keeps is bounded by
    MaxEntries and MaxCacheSize: the oldest answers go first. A request with Authorization or a
    Cookie is never served nor kept (CacheAuthorized changes that for the routes
    that answer every user alike). DynamicETag gives every GET answer of up to
    MaxBodySize bytes a strong ETag (SHA-1 of the body) and answers 304 to an
    If-None-Match that names it. }
  TRALResponseCachePlugin = class(TRALPlugin)
  private
    FCacheAuthorized: boolean;
    FCacheRoutes: TRALCacheRoutes;
    FDynamicETag: boolean;
    FMaxBodySize: IntegerRAL;
    FMaxCacheSize: Int64RAL;
    FMaxEntries: IntegerRAL;
    /// Store used when Store is not assigned.
    FOwnStore: TRALMemoryStore;
    FPrefix: StringRAL;
    /// Bytes of the answers in FSlots.
    FSize: Int64RAL;
    /// Guards FSlots, FSlotHead, FSlotCount and FSize.
    FSlotLock: TCriticalSection;
    /// The answers kept, oldest first, in a ring from FSlotHead.
    FSlots: TRALCacheSlots;
    /// Answers in FSlots.
    FSlotCount: IntegerRAL;
    /// First (oldest) answer of FSlots.
    FSlotHead: IntegerRAL;
    FStore: TRALKeyValueStore;
    FVaryHeaders: TStrings;

    /// Store, or the internal one.
    function ActiveStore: TRALKeyValueStore;
    { Keeps the answer under AKey, then takes out of the store the oldest ones
      past MaxEntries and MaxCacheSize. }
    procedure Keep(const AKey: StringRAL; const AValue: RawByteString;
      AKept, ATTL: Int64RAL);
    /// Whether ARequest may be served from and kept in the cache.
    function Cacheable(ARequest: TRALRequest): boolean;
    /// The cached route ARequest falls under, or nil.
    function CacheRouteOf(ARequest: TRALRequest): TRALCacheRoute;
    /// Key of ARequest, under the cached route ARoute, in the store.
    function KeyOf(ARequest: TRALRequest; ARoute: TRALCacheRoute): StringRAL;
    { Keeps the answer, sets the ETag, turns it into a 304 (AContext: what the request
      carried). }
    procedure ResponseReady(AResponse: TRALResponse; AContext: TObject);
    procedure SetCacheRoutes(const AValue: TRALCacheRoutes);
    procedure SetStore(const AValue: TRALKeyValueStore);
    procedure SetVaryHeaders(const AValue: TStrings);
  protected
    class function DefaultPriority: IntegerRAL; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Forgets every kept answer of this plugin's Store (its own memory store).
    procedure Clear;
    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
  published
    /// Serves and keeps answers of requests with Authorization or a Cookie.
    property CacheAuthorized: boolean read FCacheAuthorized write FCacheAuthorized default False;
    /// The routes whose answers are kept.
    property CacheRoutes: TRALCacheRoutes read FCacheRoutes write SetCacheRoutes;
    /// A strong ETag on every GET answer, and 304 for If-None-Match.
    property DynamicETag: boolean read FDynamicETag write FDynamicETag default True;
    /// Bytes of a body the cache keeps and the ETag hashes; larger ones are left alone.
    property MaxBodySize: IntegerRAL read FMaxBodySize write FMaxBodySize default 1048576;
    { Bytes of the answers this process keeps at once (64 MB); past it the
      oldest go. 0 is no limit }
    property MaxCacheSize: Int64RAL read FMaxCacheSize write FMaxCacheSize
      default RALCacheDefaultMaxSize;
    { Answers this process keeps at once (10000); past it the oldest go. 0 is
      no limit }
    property MaxEntries: IntegerRAL read FMaxEntries write FMaxEntries
      default RALCacheDefaultMaxEntries;
    /// Prefix of the keys in Store.
    property Prefix: StringRAL read FPrefix write FPrefix;
    /// Where the answers live; empty = memory of this plugin.
    property Store: TRALKeyValueStore read FStore write SetStore;
    /// Request headers that are part of the key (Accept, Accept-Language...).
    property VaryHeaders: TStrings read FVaryHeaders write SetVaryHeaders;
  end;

implementation

/// Text of the header AName of AParams; empty when absent.
function HeaderText(AParams: TRALParams; const AName: StringRAL): StringRAL;
var
  vParam: TRALParam;
begin
  Result := '';
  vParam := AParams.GetKind[AName, rpkHEADER];
  if vParam <> nil then
    Result := vParam.AsString;
end;

/// Whether the If-None-Match of a request names AETag (or is *).
function ETagMatches(const AIfNoneMatch, AETag: StringRAL): boolean;
var
  vList, vTag: StringRAL;
  vPos: IntegerRAL;
begin
  Result := False;
  vList := RALTrim(AIfNoneMatch);
  if vList = '' then
    Exit;
  if vList = '*' then
  begin
    Result := True;
    Exit;
  end;
  while vList <> '' do
  begin
    vPos := Pos(StringRAL(','), vList);
    if vPos = 0 then
      vPos := Length(vList) + 1;
    vTag := RALTrim(Copy(vList, 1, vPos - 1));
    Delete(vList, 1, vPos);
    // the weak comparison of RFC 9110 13.1.2: W/ does not count
    if Copy(vTag, 1, 2) = 'W/' then
      Delete(vTag, 1, 2);
    if vTag = AETag then
    begin
      Result := True;
      Exit;
    end;
  end;
end;

{ An entry as kept in the store: status, content type, ETag, time kept (unix ms)
  and body, the first four ending in #10. }
function PackEntry(AStatus: IntegerRAL; const AType, AETag: StringRAL; AKept: Int64RAL;
  const ABody: RawByteString): RawByteString;
begin
  Result := RawByteString(IntToStr(AStatus)) + #10 + RawByteString(AType) + #10 +
    RawByteString(AETag) + #10 + RawByteString(IntToStr(AKept)) + #10 + ABody;
end;

/// Reads a stored answer: status, type, ETag, when kept and body; False when damaged.
function UnpackEntry(const AValue: RawByteString; out AStatus: IntegerRAL;
  out AType, AETag: StringRAL; out AKept: Int64RAL; out ABody: RawByteString): boolean;
var
  vRest: RawByteString;
  vParts: array[0..3] of RawByteString;
  vInt, vPos: IntegerRAL;
begin
  Result := False;
  vRest := AValue;
  for vInt := 0 to 3 do
  begin
    vPos := Pos(#10, string(vRest));
    if vPos = 0 then
      Exit;
    vParts[vInt] := Copy(vRest, 1, vPos - 1);
    Delete(vRest, 1, vPos);
  end;
  AStatus := StrToIntDef(string(vParts[0]), 0);
  AType := StringRAL(vParts[1]);
  AETag := StringRAL(vParts[2]);
  AKept := StrToInt64Def(string(vParts[3]), 0);
  ABody := vRest;
  Result := AStatus > 0;
end;

{ TRALCacheRoute }

constructor TRALCacheRoute.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FTTL := 60;
  FKeyParams := TStringList.Create;
end;

destructor TRALCacheRoute.Destroy;
begin
  FreeAndNil(FKeyParams);
  inherited Destroy;
end;

procedure TRALCacheRoute.SetKeyParams(const AValue: TStrings);
begin
  FKeyParams.Assign(AValue);
end;

procedure TRALCacheRoute.AssignTo(Dest: TPersistent);
begin
  if Dest is TRALCacheRoute then
  begin
    TRALCacheRoute(Dest).Path := FPath;
    TRALCacheRoute(Dest).TTL := FTTL;
    TRALCacheRoute(Dest).KeyParams := FKeyParams;
  end
  else
    inherited AssignTo(Dest);
end;

function TRALCacheRoute.GetDisplayName: string;
begin
  Result := string(FPath) + ' = ' + IntToStr(FTTL) + 's';
end;

procedure TRALCacheRoute.SetPath(const AValue: StringRAL);
begin
  FPath := AValue;
  FPattern := RALPathSegments(AValue);
end;

{ TRALCacheRoutes }

function TRALCacheRoutes.AddRoute(const APath: StringRAL; ATTL: IntegerRAL): TRALCacheRoute;
begin
  Result := TRALCacheRoute(Add);
  Result.Path := APath;
  Result.TTL := ATTL;
end;

{ TRALResponseCachePlugin }

constructor TRALResponseCachePlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FOwnStore := TRALMemoryStore.Create(nil);
  FCacheRoutes := TRALCacheRoutes.Create(Self, TRALCacheRoute);
  FVaryHeaders := TStringList.Create;
  FVaryHeaders.Add('Accept');
  FDynamicETag := True;
  FMaxBodySize := 1048576;
  FMaxCacheSize := RALCacheDefaultMaxSize;
  FMaxEntries := RALCacheDefaultMaxEntries;
  FPrefix := 'ral:cache:';
  FSlotLock := TCriticalSection.Create;
end;

destructor TRALResponseCachePlugin.Destroy;
begin
  FreeAndNil(FSlotLock);
  FreeAndNil(FVaryHeaders);
  FreeAndNil(FCacheRoutes);
  FreeAndNil(FOwnStore);
  inherited Destroy;
end;

class function TRALResponseCachePlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityResponseCache;
end;

function TRALResponseCachePlugin.Phases: TRALPluginPhases;
begin
  Result := [ppProcess];
end;

procedure TRALResponseCachePlugin.Notification(AComponent: TComponent; Operation: TOperation);
begin
  if (Operation = opRemove) and (AComponent = FStore) then
    FStore := nil;
  inherited;
end;

procedure TRALResponseCachePlugin.SetCacheRoutes(const AValue: TRALCacheRoutes);
begin
  FCacheRoutes.Assign(AValue);
end;

procedure TRALResponseCachePlugin.SetStore(const AValue: TRALKeyValueStore);
begin
  if FStore <> nil then
    FStore.RemoveFreeNotification(Self);
  FStore := AValue;
  if FStore <> nil then
    FStore.FreeNotification(Self);
end;

procedure TRALResponseCachePlugin.SetVaryHeaders(const AValue: TStrings);
begin
  FVaryHeaders.Assign(AValue);
end;

function TRALResponseCachePlugin.ActiveStore: TRALKeyValueStore;
begin
  if FStore <> nil then
    Result := FStore
  else
    Result := FOwnStore;
end;

procedure TRALResponseCachePlugin.Clear;
begin
  ActiveStore.Clear;
  FSlotLock.Acquire;
  try
    FSlots := nil;
    FSlotHead := 0;
    FSlotCount := 0;
    FSize := 0;
  finally
    FSlotLock.Release;
  end;
end;

procedure TRALResponseCachePlugin.Keep(const AKey: StringRAL; const AValue: RawByteString;
  AKept, ATTL: Int64RAL);
var
  vStore: TRALKeyValueStore;
  vGone: TRALCacheSlots;
  vGoneCount, vInt, vCap, vPos: IntegerRAL;
  vSlot: TRALCacheSlot;
  vValue, vBody: RawByteString;
  vStatus: IntegerRAL;
  vType, vETag: StringRAL;
  vKept: Int64RAL;
  vOld: TRALCacheSlots;
begin
  vStore := ActiveStore;
  vStore.Put(AKey, AValue, ATTL);
  vGone := nil;
  vGoneCount := 0;
  FSlotLock.Acquire;
  try
    // the ring grows by doubling; its oldest answer stays at FSlotHead
    vCap := Length(FSlots);
    if FSlotCount = vCap then
    begin
      vOld := FSlots;
      if vCap = 0 then
        SetLength(FSlots, 64)
      else
        SetLength(FSlots, vCap * 2);
      for vInt := 0 to FSlotCount - 1 do
        FSlots[vInt] := vOld[(FSlotHead + vInt) mod vCap];
      FSlotHead := 0;
    end;
    vPos := (FSlotHead + FSlotCount) mod Length(FSlots);
    FSlots[vPos].Key := AKey;
    FSlots[vPos].Kept := AKept;
    FSlots[vPos].Expires := AKept + ATTL;
    FSlots[vPos].Size := Length(AKey) + Length(AValue);
    Inc(FSlotCount);
    Inc(FSize, FSlots[vPos].Size);
    { out go the oldest past a limit, and the ones whose TTL ended (the store
      dropped those already: they only leave the count) }
    while FSlotCount > 0 do
    begin
      vSlot := FSlots[FSlotHead];
      if not (((FMaxEntries > 0) and (FSlotCount > FMaxEntries)) or
              ((FMaxCacheSize > 0) and (FSize > FMaxCacheSize)) or
              (vSlot.Expires <= AKept)) then
        Break;
      FSlots[FSlotHead].Key := '';
      FSlotHead := (FSlotHead + 1) mod Length(FSlots);
      Dec(FSlotCount);
      Dec(FSize, vSlot.Size);
      if vSlot.Expires > AKept then
      begin
        if vGoneCount = Length(vGone) then
          SetLength(vGone, vGoneCount * 2 + 4);
        vGone[vGoneCount] := vSlot;
        Inc(vGoneCount);
      end;
    end;
  finally
    FSlotLock.Release;
  end;
  { the store is asked outside the lock (it may be Redis): an answer kept
    again under the same key since then is not this one, and stays }
  for vInt := 0 to vGoneCount - 1 do
    if vStore.Get(vGone[vInt].Key, vValue) and
       UnpackEntry(vValue, vStatus, vType, vETag, vKept, vBody) and
       (vKept = vGone[vInt].Kept) then
      vStore.Delete(vGone[vInt].Key);
end;

function TRALResponseCachePlugin.CacheRouteOf(ARequest: TRALRequest): TRALCacheRoute;
var
  vRaw, vPath: TRALRouteSegments;
  vInt: IntegerRAL;
begin
  Result := nil;
  if FCacheRoutes.Count = 0 then
    Exit;
  RALSplitRequestPath(ARequest, vRaw, vPath);
  for vInt := 0 to FCacheRoutes.Count - 1 do
    if RALPathUnder(vPath, TRALCacheRoute(FCacheRoutes.Items[vInt]).FPattern) then
    begin
      Result := TRALCacheRoute(FCacheRoutes.Items[vInt]);
      Exit;
    end;
end;

function TRALResponseCachePlugin.Cacheable(ARequest: TRALRequest): boolean;
begin
  Result := (ARequest.Method in [amGET, amHEAD]) and
    (FCacheAuthorized or ((HeaderText(ARequest.Params, 'Authorization') = '') and
     (HeaderText(ARequest.Params, 'Cookie') = '')));
end;

function TRALResponseCachePlugin.KeyOf(ARequest: TRALRequest; ARoute: TRALCacheRoute): StringRAL;
var
  vInt, vPos, vCount: IntegerRAL;
  vParam: TRALParam;
  vHost: StringRAL;
  vNames: array of StringRAL;
  vItems: array of StringRAL;
begin
  { every part encoded, so a value holding '&', '=' or '|' cannot pass for
    other params or headers; the scheme and the host in front, so two hosts
    of one server never share an answer. HEAD reads the answer of GET }
  vHost := ARequest.Host;
  for vInt := POSINISTR to RALHighStr(vHost) do
    if vHost[vInt] in ['A'..'Z'] then
      vHost[vInt] := AnsiChar(Ord(vHost[vInt]) + 32);
  Result := FPrefix + ARequest.HttpVersion + '://' + TRALHTTPCoder.EncodeURL(vHost) +
    TRALHTTPCoder.EncodeURL(ARequest.Query) + '?';
  // the params sorted by name (stable: a repeated name keeps its order)
  vCount := 0;
  vNames := nil;
  vItems := nil;
  for vInt := 0 to ARequest.Params.Count - 1 do
  begin
    vParam := ARequest.Params.Index[vInt];
    if (vParam.Kind <> rpkQUERY) or ((ARoute <> nil) and (ARoute.KeyParams.Count > 0) and
       (ARoute.KeyParams.IndexOf(string(vParam.ParamName)) < 0)) then
      Continue;
    if vCount = Length(vNames) then
    begin
      SetLength(vNames, vCount * 2 + 4);
      SetLength(vItems, vCount * 2 + 4);
    end;
    vPos := vCount;
    while (vPos > 0) and (vNames[vPos - 1] > vParam.ParamName) do
    begin
      vNames[vPos] := vNames[vPos - 1];
      vItems[vPos] := vItems[vPos - 1];
      Dec(vPos);
    end;
    vNames[vPos] := vParam.ParamName;
    vItems[vPos] := TRALHTTPCoder.EncodeURL(vParam.ParamName) + '=' +
      TRALHTTPCoder.EncodeURL(vParam.AsString) + '&';
    Inc(vCount);
  end;
  for vInt := 0 to vCount - 1 do
    Result := Result + vItems[vInt];
  for vInt := 0 to FVaryHeaders.Count - 1 do
    Result := Result + '|' + TRALHTTPCoder.EncodeURL(
      HeaderText(ARequest.Params, StringRAL(FVaryHeaders[vInt])));
end;

type
  { What the answer of a request needs from it, taken in ProcessRequest: the
    server clears the request params before the answer goes out. Its wire
    handler does the work, its finish handler frees it. }
  TRALCachePending = class
  public
    /// The answer may be stored.
    Cacheable: boolean;
    /// If-None-Match the request carried.
    IfNoneMatch: StringRAL;
    /// Cache key of the request.
    Key: StringRAL;
    /// The plugin that took the request.
    Plugin: TRALResponseCachePlugin;
    /// Cache rule that matched.
    Route: TRALCacheRoute;

    /// Finish handler: frees the object.
    procedure Done(ARequest: TRALRequest);
    /// Wire handler: stores the answer or turns it into a 304.
    procedure Ready(AResponse: TRALResponse);
  end;

procedure TRALCachePending.Done(ARequest: TRALRequest);
begin
  Free;
end;

procedure TRALCachePending.Ready(AResponse: TRALResponse);
begin
  Plugin.ResponseReady(AResponse, Self);
end;

procedure TRALResponseCachePlugin.ProcessRequest(ARequest: TRALRequest;
  AResponse: TRALResponse; var AHandled: boolean);
var
  vRoute: TRALCacheRoute;
  vValue, vBody: RawByteString;
  vStatus: IntegerRAL;
  vType, vETag: StringRAL;
  vKept: Int64RAL;
  vPending: TRALCachePending;
begin
  if not (ARequest.Method in [amGET, amHEAD]) then
    Exit;
  vRoute := CacheRouteOf(ARequest);
  if (vRoute <> nil) and Cacheable(ARequest) and
     ActiveStore.Get(KeyOf(ARequest, vRoute), vValue) and
     UnpackEntry(vValue, vStatus, vType, vETag, vKept, vBody) then
  begin
    AHandled := True;
    if (vETag <> '') and ETagMatches(HeaderText(ARequest.Params, 'If-None-Match'), vETag) then
      AResponse.Answer(HTTP_NotModified, '', vType)
    else
      AResponse.Answer(vStatus, StringRAL(vBody), vType);
    if vETag <> '' then
      AResponse.AddHeader('ETag', vETag);
    AResponse.AddHeader('X-Cache', 'HIT');
    AResponse.AddHeader('Age', StringRAL(IntToStr((ActiveStore.Current - vKept) div 1000)));
    Exit;
  end;
  // the answer the route gives: kept, tagged, or turned into a 304
  if (vRoute = nil) and not FDynamicETag then
    Exit;
  vPending := TRALCachePending.Create;
  vPending.Plugin := Self;
  vPending.Route := vRoute;
  vPending.Cacheable := (vRoute <> nil) and Cacheable(ARequest);
  if vPending.Cacheable then
    vPending.Key := KeyOf(ARequest, vRoute);
  vPending.IfNoneMatch := HeaderText(ARequest.Params, 'If-None-Match');
  AResponse.AddWireHandler({$IFDEF FPC}@{$ENDIF}vPending.Ready);
  ARequest.AddFinishHandler({$IFDEF FPC}@{$ENDIF}vPending.Done);
end;

procedure TRALResponseCachePlugin.ResponseReady(AResponse: TRALResponse; AContext: TObject);
var
  vPending: TRALCachePending;
  vBody: StringRAL;
  vETag, vType: StringRAL;
  vHash: TRALSHA1;
  vParam: TRALParam;
  vKept: Int64RAL;
begin
  vPending := TRALCachePending(AContext);
  if (AResponse.StatusCode <> HTTP_OK) or AResponse.Committed then
    Exit;
  // a file or a large body is not hashed nor kept
  vParam := AResponse.Params.SingleBody;
  if (vParam = nil) or (not vParam.IsText) or (vParam.Size > FMaxBodySize) then
    Exit;
  vBody := vParam.AsString;
  vETag := HeaderText(AResponse.Params, 'ETag');
  if FDynamicETag and (vETag = '') then
  begin
    vHash := TRALSHA1.Create;
    try
      vHash.OutputType := rhotHex;
      vETag := '"' + Copy(vHash.HashAsString(vBody), 1, 32) + '"';
    finally
      vHash.Free;
    end;
    AResponse.AddHeader('ETag', vETag);
  end;
  vType := AResponse.ContentType;
  if vPending.Cacheable then
  begin
    vKept := ActiveStore.Current;
    Keep(vPending.Key, PackEntry(HTTP_OK, vType, vETag, vKept, RawByteString(vBody)),
      vKept, Int64RAL(vPending.Route.TTL) * 1000);
    AResponse.AddHeader('X-Cache', 'MISS');
  end;
  if (vETag <> '') and ETagMatches(vPending.IfNoneMatch, vETag) then
    AResponse.Answer(HTTP_NotModified, '', vType);
end;

end.
