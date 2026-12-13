/// Class for Threading definitions and critical session controllers
unit RALThreadSafe;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes;

type

  /// Base of the objects guarded by their own critical section.
  TRALThreadSafe = class
  protected
    /// The lock.
    FCriticalSection: TCriticalSection;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    /// Takes the lock.
    procedure Lock;
    /// Releases the lock.
    procedure Unlock;
  end;

  { A map of text keys to objects, behind a lock. Keys compare as RALSameName
    does (ASCII case folded, no locale) and are found through a keyed hash
    (RALKeyedHash: keys a client picks cannot share one chain), so finding,
    adding and removing a key cost the same however many keys there are.
    Entries keep the order they were added or last touched (Touch): First is
    the one left alone longest.

    The methods that take a key (Add, AddObject, Exists, ObjectByItem,
    Remove) and Clear take the lock themselves. The entry methods (Find,
    Insert, First, Next, Delete, Touch, Keys, Objects) do not: call them
    between Lock and Unlock, which is also how a check and a change are made
    one step. An entry handle is valid only until the lock is released or the
    entry deleted.

    Upgrade note (2.0): this was a sorted TStringList handed out by Lock. Lock
    now only takes the lock and returns nothing; Get, GetName, GetObject,
    Remove by index and Values are gone (walk the entries with First and Next,
    in the order above, not sorted). }
  TRALStringListSafe = class(TRALThreadSafe)
  private type
    /// One key with its object, in a bucket chain and in the order list.
    TEntry = record
      /// The key, as it was added.
      Key: StringRAL;
      /// The object of the key (owned only when Clear or Delete free it).
      Obj: TObject;
      /// RALKeyedHash of Key, folded.
      Hash: Cardinal;
      /// The next entry of the same bucket; in a free slot, the next free slot.
      Chain: IntegerRAL;
      /// The entry before this one in the order list, or -1.
      Prev: IntegerRAL;
      /// The entry after this one in the order list, or -1.
      Next: IntegerRAL;
    end;
  private
    /// First entry of each bucket, or -1; a power of two long.
    FBuckets: array of IntegerRAL;
    /// Entries in use.
    FCount: IntegerRAL;
    /// The slots; free ones are chained from FFree.
    FEntries: array of TEntry;
    /// First free slot, or -1.
    FFree: IntegerRAL;
    /// Oldest entry of the order list, or -1.
    FHead: IntegerRAL;
    /// Newest entry of the order list, or -1.
    FTail: IntegerRAL;
    /// Slots of FEntries ever used: the ones past it were never handed out.
    FUsed: IntegerRAL;

    /// The entry of AItem whose hash is AHash, or -1.
    function FindHashed(const AItem: StringRAL; AHash: Cardinal): IntegerRAL;
    function GetKey(AEntry: IntegerRAL): StringRAL;
    function GetObject(AEntry: IntegerRAL): TObject;
    /// Puts AEntry at the newest end of the order list.
    procedure LinkLast(AEntry: IntegerRAL);
    /// Twice the buckets, every entry chained again.
    procedure Rehash;
    procedure SetObject(AEntry: IntegerRAL; AValue: TObject);
    /// Takes AEntry off the order list.
    procedure Unlink(AEntry: IntegerRAL);
  public
    constructor Create; override;
    destructor Destroy; override;

    /// Adds AItem with no object; nothing when it is there.
    procedure Add(const AItem: StringRAL);
    { Adds AItem with AObject. False when AItem was there: nothing is added
      and AObject stays with the caller, who frees it or it leaks. }
    function AddObject(const AItem: StringRAL; AObject: TObject): boolean;
    /// Removes every entry, freeing the objects with AFreeObjects.
    procedure Clear(AFreeObjects: boolean = False);
    /// Number of entries; read without the lock, exact while the caller holds it.
    function Count: IntegerRAL;
    /// Under Lock: removes AEntry, freeing its object with AFreeObject.
    procedure Delete(AEntry: IntegerRAL; AFreeObject: boolean = False);
    /// Whether AItem is there.
    function Exists(const AItem: StringRAL): boolean;
    /// Under Lock: the entry of AItem, or -1.
    function Find(const AItem: StringRAL): IntegerRAL;
    /// Under Lock: the oldest entry (added or touched longest ago), or -1.
    function First: IntegerRAL;
    { Under Lock: adds AItem with AObject as the newest entry and returns it;
      when AItem is there, returns its entry and leaves its object alone. }
    function Insert(const AItem: StringRAL; AObject: TObject): IntegerRAL;
    /// Whether there is no entry; read without the lock.
    function IsEmpty: boolean;
    /// Under Lock: the entry after AEntry in the order of First, or -1.
    function Next(AEntry: IntegerRAL): IntegerRAL;
    /// The object of AItem, or nil.
    function ObjectByItem(const AItem: StringRAL): TObject;
    /// Removes AItem, freeing its object with AFreeObjects.
    procedure Remove(const AItem: StringRAL; AFreeObjects: boolean = False);
    /// Under Lock: makes AEntry the newest entry.
    procedure Touch(AEntry: IntegerRAL);

    /// Under Lock: the key of AEntry.
    property Keys[AEntry: IntegerRAL]: StringRAL read GetKey;
    /// Under Lock: the object of AEntry.
    property Objects[AEntry: IntegerRAL]: TObject read GetObject write SetObject;
  end;

  { The current version of something every request reads while the
    configuration may replace it - read with no lock at all. Publish puts a
    new version in place with one atomic write, and the version it replaces
    is kept, not freed, until this object goes: a request that took it a
    moment before is still reading it. A version is never changed after it is
    published, so a request sees one consistent whole, never half of each.
    What is kept grows by one per change, and a change is someone editing the
    configuration, not a request. }
  TRALSnapshots = class(TRALThreadSafe)
  private
    FCurrent: TObject;
    /// Snapshots replaced, kept alive until the owner is freed.
    FRetired: TList;
  public
    constructor Create; override;
    destructor Destroy; override;

    /// Makes AValue the current version, owned by this object from here on
    procedure Publish(AValue: TObject);

    { The current version, nil before the first Publish. Never freed while
      this object lives, whatever is published after it. }
    property Current: TObject read FCurrent;
  end;

implementation

uses
  RALTools;

const
  /// Buckets of an empty map: grown by doubling as keys arrive.
  cFirstBuckets = 16;

{ The pointer swapped with a full barrier, so a reader on another core that
  sees the new version also sees everything written into it before }
function ExchangePointer(var ATarget: Pointer; AValue: Pointer): Pointer;
begin
  {$IFDEF FPC}
  Result := InterlockedExchange(ATarget, AValue);
  {$ELSE}
  {$IFDEF DELPHIXE3UP}
  Result := AtomicExchange(ATarget, AValue);
  {$ELSE}
  Result := TInterlocked.Exchange(ATarget, AValue);
  {$ENDIF}
  {$ENDIF}
end;

{ TRALSnapshots }

constructor TRALSnapshots.Create;
begin
  inherited Create;
  FRetired := TList.Create;
end;

destructor TRALSnapshots.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to Pred(FRetired.Count) do
    TObject(FRetired[vInt]).Free;
  FreeAndNil(FRetired);
  FreeAndNil(FCurrent);
  inherited Destroy;
end;

procedure TRALSnapshots.Publish(AValue: TObject);
var
  vOld: TObject;
begin
  { one writer at a time, for the list of retired versions; the readers never
    take this lock }
  Lock;
  try
    vOld := TObject(ExchangePointer(Pointer(FCurrent), Pointer(AValue)));
    if vOld <> nil then
      FRetired.Add(vOld);
  finally
    Unlock;
  end;
end;

{ TRALStringListSafe }

constructor TRALStringListSafe.Create;
var
  vInt: IntegerRAL;
begin
  inherited Create;
  SetLength(FBuckets, cFirstBuckets);
  for vInt := 0 to High(FBuckets) do
    FBuckets[vInt] := -1;
  FFree := -1;
  FHead := -1;
  FTail := -1;
end;

destructor TRALStringListSafe.Destroy;
begin
  Clear(True);
  inherited Destroy;
end;

function TRALStringListSafe.FindHashed(const AItem: StringRAL; AHash: Cardinal): IntegerRAL;
begin
  Result := FBuckets[AHash and Cardinal(High(FBuckets))];
  while (Result >= 0) and ((FEntries[Result].Hash <> AHash) or
        (not RALSameName(FEntries[Result].Key, AItem))) do
    Result := FEntries[Result].Chain;
end;

function TRALStringListSafe.GetKey(AEntry: IntegerRAL): StringRAL;
begin
  Result := FEntries[AEntry].Key;
end;

function TRALStringListSafe.GetObject(AEntry: IntegerRAL): TObject;
begin
  Result := FEntries[AEntry].Obj;
end;

procedure TRALStringListSafe.SetObject(AEntry: IntegerRAL; AValue: TObject);
begin
  FEntries[AEntry].Obj := AValue;
end;

procedure TRALStringListSafe.Unlink(AEntry: IntegerRAL);
var
  vPrev, vNext: IntegerRAL;
begin
  vPrev := FEntries[AEntry].Prev;
  vNext := FEntries[AEntry].Next;
  if vPrev >= 0 then
    FEntries[vPrev].Next := vNext
  else
    FHead := vNext;
  if vNext >= 0 then
    FEntries[vNext].Prev := vPrev
  else
    FTail := vPrev;
end;

procedure TRALStringListSafe.LinkLast(AEntry: IntegerRAL);
begin
  FEntries[AEntry].Prev := FTail;
  FEntries[AEntry].Next := -1;
  if FTail >= 0 then
    FEntries[FTail].Next := AEntry
  else
    FHead := AEntry;
  FTail := AEntry;
end;

procedure TRALStringListSafe.Rehash;
var
  vInt, vBucket: IntegerRAL;
begin
  SetLength(FBuckets, Length(FBuckets) * 2);
  for vInt := 0 to High(FBuckets) do
    FBuckets[vInt] := -1;
  // the free slots keep their own chain; only the entries in use are rechained
  vInt := FHead;
  while vInt >= 0 do
  begin
    vBucket := FEntries[vInt].Hash and Cardinal(High(FBuckets));
    FEntries[vInt].Chain := FBuckets[vBucket];
    FBuckets[vBucket] := vInt;
    vInt := FEntries[vInt].Next;
  end;
end;

procedure TRALStringListSafe.Add(const AItem: StringRAL);
begin
  Lock;
  try
    Insert(AItem, nil);
  finally
    Unlock;
  end;
end;

function TRALStringListSafe.AddObject(const AItem: StringRAL; AObject: TObject): boolean;
begin
  Lock;
  try
    Result := Find(AItem) < 0;
    if Result then
      Insert(AItem, AObject);
  finally
    Unlock;
  end;
end;

procedure TRALStringListSafe.Clear(AFreeObjects: boolean);
var
  vInt: IntegerRAL;
begin
  Lock;
  try
    if AFreeObjects then
    begin
      vInt := FHead;
      while vInt >= 0 do
      begin
        FreeAndNil(FEntries[vInt].Obj);
        vInt := FEntries[vInt].Next;
      end;
    end;
    // the slots go with their keys; the buckets back to the first size
    FEntries := nil;
    SetLength(FBuckets, cFirstBuckets);
    for vInt := 0 to High(FBuckets) do
      FBuckets[vInt] := -1;
    FCount := 0;
    FUsed := 0;
    FFree := -1;
    FHead := -1;
    FTail := -1;
  finally
    Unlock;
  end;
end;

function TRALStringListSafe.Count: IntegerRAL;
begin
  Result := FCount;
end;

procedure TRALStringListSafe.Delete(AEntry: IntegerRAL; AFreeObject: boolean);
var
  vPrev, vNext: IntegerRAL;
  vBucket: Cardinal;
begin
  vBucket := FEntries[AEntry].Hash and Cardinal(High(FBuckets));
  // off its bucket chain: the chains are a few entries long
  vPrev := -1;
  vNext := FBuckets[vBucket];
  while vNext <> AEntry do
  begin
    vPrev := vNext;
    vNext := FEntries[vNext].Chain;
  end;
  if vPrev >= 0 then
    FEntries[vPrev].Chain := FEntries[AEntry].Chain
  else
    FBuckets[vBucket] := FEntries[AEntry].Chain;
  Unlink(AEntry);
  if AFreeObject then
    FEntries[AEntry].Obj.Free;
  FEntries[AEntry].Obj := nil;
  FEntries[AEntry].Key := '';
  FEntries[AEntry].Chain := FFree;
  FFree := AEntry;
  Dec(FCount);
end;

function TRALStringListSafe.Exists(const AItem: StringRAL): boolean;
begin
  Lock;
  try
    Result := Find(AItem) >= 0;
  finally
    Unlock;
  end;
end;

function TRALStringListSafe.Find(const AItem: StringRAL): IntegerRAL;
begin
  if FCount = 0 then
    Result := -1
  else
    Result := FindHashed(AItem, RALKeyedHash(AItem, True));
end;

function TRALStringListSafe.First: IntegerRAL;
begin
  Result := FHead;
end;

function TRALStringListSafe.Insert(const AItem: StringRAL; AObject: TObject): IntegerRAL;
var
  vHash: Cardinal;
  vBucket: IntegerRAL;
begin
  vHash := RALKeyedHash(AItem, True);
  Result := FindHashed(AItem, vHash);
  if Result >= 0 then
    Exit;
  if FCount >= Length(FBuckets) then
    Rehash;
  if FFree >= 0 then
  begin
    Result := FFree;
    FFree := FEntries[Result].Chain;
  end
  else
  begin
    if FUsed = Length(FEntries) then
      SetLength(FEntries, Length(FBuckets));
    Result := FUsed;
    Inc(FUsed);
  end;
  vBucket := vHash and Cardinal(High(FBuckets));
  FEntries[Result].Key := AItem;
  FEntries[Result].Obj := AObject;
  FEntries[Result].Hash := vHash;
  FEntries[Result].Chain := FBuckets[vBucket];
  FBuckets[vBucket] := Result;
  LinkLast(Result);
  Inc(FCount);
end;

function TRALStringListSafe.IsEmpty: boolean;
begin
  { outside the lock: a plain field read, stale the instant it returns either
    way, so a caller takes it as a hint. The security lists, empty on most
    servers, are asked this on every request }
  Result := FCount = 0;
end;

function TRALStringListSafe.Next(AEntry: IntegerRAL): IntegerRAL;
begin
  Result := FEntries[AEntry].Next;
end;

function TRALStringListSafe.ObjectByItem(const AItem: StringRAL): TObject;
var
  vEntry: IntegerRAL;
begin
  Result := nil;
  Lock;
  try
    vEntry := Find(AItem);
    if vEntry >= 0 then
      Result := FEntries[vEntry].Obj;
  finally
    Unlock;
  end;
end;

procedure TRALStringListSafe.Remove(const AItem: StringRAL; AFreeObjects: boolean);
var
  vEntry: IntegerRAL;
begin
  Lock;
  try
    vEntry := Find(AItem);
    if vEntry >= 0 then
      Delete(vEntry, AFreeObjects);
  finally
    Unlock;
  end;
end;

procedure TRALStringListSafe.Touch(AEntry: IntegerRAL);
begin
  if AEntry = FTail then
    Exit;
  Unlink(AEntry);
  LinkLast(AEntry);
end;

{ TRALThreadSafe }

constructor TRALThreadSafe.Create;
begin
  inherited Create;
  FCriticalSection := TCriticalSection.Create;
end;

destructor TRALThreadSafe.Destroy;
begin
  FreeAndNil(FCriticalSection);
  inherited Destroy;
end;

procedure TRALThreadSafe.Lock;
begin
  FCriticalSection.Enter;
end;

procedure TRALThreadSafe.Unlock;
begin
  FCriticalSection.Leave;
end;

end.
