{ The outbound queue of a chat channel: ordered per conversation, spaced by a
  three-level token-bucket limiter, held by a 429 and retried on transient failures. }
unit RALChatOutbox;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs, Contnrs,
  RALTypes, RALConsts, RALTools, RALChatMessage, RALChatChannel;

const
  { The most items an outbox holds waiting by default (TRALChatBot.MaxQueued): a
    platform that stops answering cannot fill the memory. }
  cRALChatMaxQueued = 100000;

type
  /// The clock of the limiter and the outbox, in milliseconds; a test moves it by hand.
  TRALChatClock = function: Int64RAL of object;

  /// One token bucket: Burst tokens at most, refilled at a rate per millisecond.
  TRALChatBucket = class
  private
    /// The most tokens the bucket holds.
    FBurst: Double;
    /// When the bucket was last refilled.
    FLast: Int64RAL;
    /// Tokens added per millisecond.
    FRate: Double;
    /// Tokens in the bucket now.
    FTokens: Double;
  public
    /// A full bucket for ARate tokens per second and ABurst at once.
    constructor Create(ARate: Double; ABurst: Integer; ANow: Int64RAL);

    /// Takes a token (the bucket may go below zero: the debt delays the next).
    procedure Take(ANow: Int64RAL);
    /// Milliseconds until a token is there; 0 when one is.
    function WaitMs(ANow: Int64RAL): Int64RAL;
  end;

  /// A hold a 429 put on a conversation.
  TRALChatHold = class
  public
    /// Until when, in clock milliseconds.
    Expires: Int64RAL;
  end;

  { The three levels of limit and the holds a 429 puts: not thread-safe, the
    outbox calls it under its lock. }
  TRALChatLimiter = class
  private
    /// The channel is held until this time.
    FBlockedAll: Int64RAL;
    /// Holds on conversations, by conversation key.
    FBlockedChats: TStringList;
    /// The bucket of each conversation.
    FChatBuckets: TStringList;
    /// The bucket of each pair.
    FPairBuckets: TStringList;
    /// Messages per second to a conversation.
    FPerChat: Double;
    /// Messages that may go at once to a conversation.
    FPerChatBurst: Integer;
    /// Messages per second to a pair.
    FPerPair: Double;
    /// Messages that may go at once to a pair.
    FPerPairBurst: Integer;
    /// The bucket of the whole channel.
    FTotal: TRALChatBucket;
    /// Messages that may go at once through the channel.
    FTotalBurst: Integer;
    /// Messages per second through the channel.
    FTotalRate: Double;

    /// The bucket of AKey in AList, created full when new; nil when ARate is 0.
    function BucketOf(AList: TStringList; const AKey: string; ARate: Double;
      ABurst: Integer; ANow: Int64RAL): TRALChatBucket;
    /// Forgets the buckets that have been full for a long while.
    procedure Prune(AList: TStringList; ANow: Int64RAL);
  public
    constructor Create;
    destructor Destroy; override;

    /// Holds the whole channel until AUntil.
    procedure BlockAll(AUntil: Int64RAL);
    /// Holds one conversation until AUntil.
    procedure BlockChat(const AChat: string; AUntil: Int64RAL);
    { When the levels of AChat and APair (its hold, its bucket, the pair's bucket) let
      a message go, in clock milliseconds; ANow when they do now. }
    function ChatAt(const AChat, APair: string; ANow: Int64RAL): Int64RAL;
    /// Sets the rates (changed ones start new buckets); True when one changed.
    function Configure(ARates: TRALChatRates): Boolean;
    { When the levels of the whole channel (its hold, its bucket) let a message go,
      in clock milliseconds; ANow when they do now. }
    function GlobalAt(ANow: Int64RAL): Int64RAL;
    /// Takes a token at each level for a message to AChat and APair.
    procedure Take(const AChat, APair: string; ANow: Int64RAL);
    /// Milliseconds a message to AChat and APair must still wait; 0 = it may go now.
    function WaitMs(const AChat, APair: string; ANow: Int64RAL): Int64RAL;
  end;

  /// How an outbox item ended.
  TRALChatOutDone = procedure(AChannel: TRALChatChannel; AKind: TRALChatOutKind;
    AMessage: TRALChatMessage; const AResult: TRALChatSendResult; AAttempts: Integer) of object;

  TRALChatOutbox = class;

  /// The thread that delivers.
  TRALChatOutThread = class(TThread)
  private
    /// The outbox the thread works for.
    FOwner: TRALChatOutbox;
  protected
    procedure Execute; override;
  public
    /// Creates the TRALChatOutThread.
    constructor Create(AOwner: TRALChatOutbox);
  end;

  /// One thing to deliver.
  TRALChatOutItem = class
  public
    /// Whether the waiter has gone and the worker frees the item.
    Abandoned: Boolean;
    /// New attempts made.
    Attempts: Integer;
    /// The conversation's key.
    ChatKey: string;
    /// Whether the item ended (for a waiter).
    Done: Boolean;
    /// What to do.
    Kind: TRALChatOutKind;
    /// The message (owned).
    Message: TRALChatMessage;
    /// Not before this time.
    NotBefore: Int64RAL;
    /// The pair's key.
    PairKey: string;
    /// How it ended.
    Result: TRALChatSendResult;
    /// Its place in the queue order of the outbox.
    Seq: Int64RAL;
    /// The message acted on by an edit or a delete.
    TargetId: StringRAL;
    /// Signalled when it ends, for SendWait.
    Waiter: TEvent;

    destructor Destroy; override;
  end;

  /// The items of one conversation that wait, in queue order.
  TRALChatOutConv = class
  private
    /// The items (TRALChatOutItem, not owned); the first one waiting is at FHead.
    FItems: TList;
    /// The index of the first item waiting.
    FHead: Integer;
  public
    /// When the first item may go at the soonest: the key of the waiting heap.
    At: Int64RAL;
    /// Whether its first item is being delivered (it is in no heap meanwhile).
    Busy: Boolean;
    /// RALKeyedHash of Key.
    Hash: Cardinal;
    /// The conversation's key (the chat id).
    Key: string;
    /// The next conversation of the same hash bucket of the outbox.
    Next: TRALChatOutConv;

    /// Creates the TRALChatOutConv of AKey, whose hash is AHash.
    constructor Create(const AKey: string; AHash: Cardinal);
    destructor Destroy; override;

    /// Queues AItem after the others.
    procedure Add(AItem: TRALChatOutItem);
    /// How many items wait.
    function Count: Integer;
    /// Takes the first item out of the queue (it is not freed).
    procedure Drop;
    /// The first item; the conversation is never empty while it exists.
    function First: TRALChatOutItem;
  end;

  /// Conversations: the hash table of an outbox.
  TRALChatOutConvs = array of TRALChatOutConv;

  { A binary heap of conversations, by At and then by the queue order of their first
    item, or by that order only. }
  TRALChatOutHeap = class
  private
    /// Orders by the queue order only.
    FBySeq: Boolean;
    FCount: Integer;
    /// The heap, FCount of it in use.
    FItems: array of TRALChatOutConv;

    /// Whether A comes before B.
    function Before(A, B: TRALChatOutConv): Boolean;
    /// Moves the conversation at AIndex down to its place.
    procedure SiftDown(AIndex: Integer);
    /// Moves the conversation at AIndex up to its place.
    procedure SiftUp(AIndex: Integer);
  public
    /// A heap by queue order only when ABySeq, else by At first.
    constructor Create(ABySeq: Boolean);

    /// Empties the heap (the conversations are not freed).
    procedure Clear;
    /// Takes the first conversation out; nil when empty.
    function Pop: TRALChatOutConv;
    /// Adds AConv.
    procedure Push(AConv: TRALChatOutConv);
    /// The first conversation; nil when empty.
    function Top: TRALChatOutConv;

    /// How many conversations it holds.
    property Count: Integer read FCount;
  end;

  { The outbox of one channel. Delivery runs on a thread of its own, in queue order
    per conversation; OnDone runs on that thread. Choosing the next delivery costs
    O(log n) amortized in the conversations that wait. }
  TRALChatOutbox = class
  private
    FChannel: TRALChatChannel;
    FClock: TRALChatClock;
    /// How many conversations wait.
    FConvCount: Integer;
    { The conversations that wait (owned), a hash table chained by Next, its length
      a power of two }
    FConvs: TRALChatOutConvs;
    /// How many items wait.
    FCount: Integer;
    /// Spaces the deliveries.
    FLimiter: TRALChatLimiter;
    /// Guards the shared state.
    FLock: TCriticalSection;
    FMaxPending: Integer;
    /// The queue order of the next item.
    FNextSeq: Int64RAL;
    FOnDone: TRALChatOutDone;
    { The conversations whose levels let them go by the time the channel's do, by
      queue order (checked again when taken). }
    FReady: TRALChatOutHeap;
    /// Whether the outbox was stopped.
    FStopped: Boolean;
    /// The delivery thread, started with the first item.
    FThread: TRALChatOutThread;
    /// The other conversations, by At (a time they cannot go before).
    FWaiting: TRALChatOutHeap;
    /// Wakes the delivery thread.
    FWake: TEvent;

    /// Queues an item and starts the thread when needed.
    procedure Add(AItem: TRALChatOutItem);
    /// When the first item of AConv may go by its own levels, at the soonest.
    function ConvAt(AConv: TRALChatOutConv; ANow: Int64RAL): Int64RAL;
    /// The conversation of AKey; nil when none waits and not ACreate.
    function ConvOf(const AKey: string; ACreate: Boolean): TRALChatOutConv;
    /// Takes AConv, empty now, out of the table and frees it.
    procedure DropConv(AConv: TRALChatOutConv);
    /// The text of AText without the channel's token.
    function Mask(const AText: StringRAL): StringRAL;
    /// Builds the item of an operation.
    function NewItem(AKind: TRALChatOutKind; AMessage: TRALChatMessage;
      const ATargetId: StringRAL): TRALChatOutItem;
    /// The time of the clock, in milliseconds.
    function Now: Int64RAL;
    /// Delivers one item and settles its fate.
    procedure Process(AItem: TRALChatOutItem);
    /// Puts every conversation that waits back to be judged again (the rates changed).
    procedure Requeue;
    /// The delivery loop.
    procedure Run;
  public
    /// Creates the TRALChatOutbox.
    constructor Create(AChannel: TRALChatChannel);
    destructor Destroy; override;

    /// Queues AMessage (the outbox owns it); how it ended comes to OnDone.
    procedure Enqueue(AKind: TRALChatOutKind; AMessage: TRALChatMessage;
      const ATargetId: StringRAL = '');
    /// How many items wait.
    function Pending: Integer;
    { Queues AMessage and waits for it to end: False when ATimeoutMs passed first
      (it is still delivered), else True with the outcome in AResult. }
    function SendWait(AKind: TRALChatOutKind; AMessage: TRALChatMessage;
      const ATargetId: StringRAL; ATimeoutMs: Integer; out AResult: TRALChatSendResult): Boolean;
    /// Stops the thread; what is still queued fails.
    procedure Stop;

    /// The channel the outbox delivers through.
    property Channel: TRALChatChannel read FChannel;
    /// The clock; unset, the monotonic one.
    property Clock: TRALChatClock read FClock write FClock;
    { The most items that may wait (cRALChatMaxQueued by default); past it Enqueue and
      SendWait raise ERALChatError and free the message. 0 = no limit. }
    property MaxPending: Integer read FMaxPending write FMaxPending;
    /// Tells how every item ended.
    property OnDone: TRALChatOutDone read FOnDone write FOnDone;
  end;

implementation

{ TRALChatBucket }

constructor TRALChatBucket.Create(ARate: Double; ABurst: Integer; ANow: Int64RAL);
begin
  inherited Create;
  FRate := ARate / 1000;
  if ABurst < 1 then
    ABurst := 1;
  FBurst := ABurst;
  FTokens := ABurst;
  FLast := ANow;
end;

procedure TRALChatBucket.Take(ANow: Int64RAL);
begin
  WaitMs(ANow);
  FTokens := FTokens - 1;
end;

function TRALChatBucket.WaitMs(ANow: Int64RAL): Int64RAL;
begin
  if ANow > FLast then
  begin
    FTokens := FTokens + (ANow - FLast) * FRate;
    if FTokens > FBurst then
      FTokens := FBurst;
    FLast := ANow;
  end;
  if FTokens >= 1 then
    Result := 0
  else
    Result := Trunc((1 - FTokens) / FRate) + 1;
end;

{ TRALChatLimiter }

constructor TRALChatLimiter.Create;
begin
  inherited Create;
  // the keys are the platforms' ids, which differ by case
  FBlockedChats := TRALChatKeyList.Create;
  FBlockedChats.Sorted := True;
  FBlockedChats.Duplicates := dupIgnore;
  FChatBuckets := TRALChatKeyList.Create;
  FChatBuckets.Sorted := True;
  FPairBuckets := TRALChatKeyList.Create;
  FPairBuckets.Sorted := True;
end;

destructor TRALChatLimiter.Destroy;
var
  vIdx: Integer;
begin
  for vIdx := 0 to FChatBuckets.Count - 1 do
    FChatBuckets.Objects[vIdx].Free;
  for vIdx := 0 to FPairBuckets.Count - 1 do
    FPairBuckets.Objects[vIdx].Free;
  for vIdx := 0 to FBlockedChats.Count - 1 do
    FBlockedChats.Objects[vIdx].Free;
  FBlockedChats.Free;
  FChatBuckets.Free;
  FPairBuckets.Free;
  FTotal.Free;
  inherited Destroy;
end;

procedure TRALChatLimiter.BlockAll(AUntil: Int64RAL);
begin
  if AUntil > FBlockedAll then
    FBlockedAll := AUntil;
end;

procedure TRALChatLimiter.BlockChat(const AChat: string; AUntil: Int64RAL);
var
  vIdx: Integer;
begin
  vIdx := FBlockedChats.IndexOf(AChat);
  if vIdx < 0 then
    vIdx := FBlockedChats.AddObject(AChat, TRALChatHold.Create);
  if AUntil > TRALChatHold(FBlockedChats.Objects[vIdx]).Expires then
    TRALChatHold(FBlockedChats.Objects[vIdx]).Expires := AUntil;
end;

function TRALChatLimiter.BucketOf(AList: TStringList; const AKey: string; ARate: Double;
  ABurst: Integer; ANow: Int64RAL): TRALChatBucket;
var
  vIdx: Integer;
begin
  Result := nil;
  if ARate <= 0 then
    Exit;
  vIdx := AList.IndexOf(AKey);
  if vIdx < 0 then
  begin
    if AList.Count >= 2000 then
      Prune(AList, ANow);
    vIdx := AList.AddObject(AKey, TRALChatBucket.Create(ARate, ABurst, ANow));
  end;
  Result := TRALChatBucket(AList.Objects[vIdx]);
end;

function TRALChatLimiter.ChatAt(const AChat, APair: string; ANow: Int64RAL): Int64RAL;
var
  vBucket: TRALChatBucket;
  vIdx: Integer;
  vAt: Int64RAL;
begin
  Result := ANow;
  vIdx := FBlockedChats.IndexOf(AChat);
  if vIdx >= 0 then
  begin
    vAt := TRALChatHold(FBlockedChats.Objects[vIdx]).Expires;
    if vAt > Result then
      Result := vAt
    else
    begin
      FBlockedChats.Objects[vIdx].Free;
      FBlockedChats.Delete(vIdx);
    end;
  end;
  vBucket := BucketOf(FChatBuckets, AChat, FPerChat, FPerChatBurst, ANow);
  if vBucket <> nil then
  begin
    vAt := ANow + vBucket.WaitMs(ANow);
    if vAt > Result then
      Result := vAt;
  end;
  vBucket := BucketOf(FPairBuckets, APair, FPerPair, FPerPairBurst, ANow);
  if vBucket <> nil then
  begin
    vAt := ANow + vBucket.WaitMs(ANow);
    if vAt > Result then
      Result := vAt;
  end;
end;

function TRALChatLimiter.Configure(ARates: TRALChatRates): Boolean;
var
  vIdx: Integer;
begin
  Result := not ((FTotalRate = ARates.Total) and (FTotalBurst = ARates.TotalBurst) and
     (FPerChat = ARates.PerChat) and (FPerChatBurst = ARates.PerChatBurst) and
     (FPerPair = ARates.PerPair) and (FPerPairBurst = ARates.PerPairBurst));
  if not Result then
    Exit;
  FTotalRate := ARates.Total;
  FTotalBurst := ARates.TotalBurst;
  FPerChat := ARates.PerChat;
  FPerChatBurst := ARates.PerChatBurst;
  FPerPair := ARates.PerPair;
  FPerPairBurst := ARates.PerPairBurst;
  FreeAndNil(FTotal);
  for vIdx := 0 to FChatBuckets.Count - 1 do
    FChatBuckets.Objects[vIdx].Free;
  FChatBuckets.Clear;
  for vIdx := 0 to FPairBuckets.Count - 1 do
    FPairBuckets.Objects[vIdx].Free;
  FPairBuckets.Clear;
end;

function TRALChatLimiter.GlobalAt(ANow: Int64RAL): Int64RAL;
var
  vAt: Int64RAL;
begin
  Result := ANow;
  if FBlockedAll > Result then
    Result := FBlockedAll;
  if FTotalRate > 0 then
  begin
    if FTotal = nil then
      FTotal := TRALChatBucket.Create(FTotalRate, FTotalBurst, ANow);
    vAt := ANow + FTotal.WaitMs(ANow);
    if vAt > Result then
      Result := vAt;
  end;
end;

procedure TRALChatLimiter.Prune(AList: TStringList; ANow: Int64RAL);
var
  vIdx: Integer;
begin
  // a bucket idle for a minute is full again: forgetting it changes nothing
  for vIdx := AList.Count - 1 downto 0 do
    if TRALChatBucket(AList.Objects[vIdx]).WaitMs(ANow + 60000) = 0 then
      if TRALChatBucket(AList.Objects[vIdx]).WaitMs(ANow) = 0 then
      begin
        AList.Objects[vIdx].Free;
        AList.Delete(vIdx);
      end;
end;

procedure TRALChatLimiter.Take(const AChat, APair: string; ANow: Int64RAL);
var
  vBucket: TRALChatBucket;
begin
  if FTotalRate > 0 then
  begin
    if FTotal = nil then
      FTotal := TRALChatBucket.Create(FTotalRate, FTotalBurst, ANow);
    FTotal.Take(ANow);
  end;
  vBucket := BucketOf(FChatBuckets, AChat, FPerChat, FPerChatBurst, ANow);
  if vBucket <> nil then
    vBucket.Take(ANow);
  vBucket := BucketOf(FPairBuckets, APair, FPerPair, FPerPairBurst, ANow);
  if vBucket <> nil then
    vBucket.Take(ANow);
end;

function TRALChatLimiter.WaitMs(const AChat, APair: string; ANow: Int64RAL): Int64RAL;
var
  vAt: Int64RAL;
begin
  Result := GlobalAt(ANow);
  vAt := ChatAt(AChat, APair, ANow);
  if vAt > Result then
    Result := vAt;
  Result := Result - ANow;
end;

{ TRALChatOutThread }

constructor TRALChatOutThread.Create(AOwner: TRALChatOutbox);
begin
  FOwner := AOwner;
  inherited Create(False);
end;

procedure TRALChatOutThread.Execute;
begin
  FOwner.Run;
end;

{ TRALChatOutItem }

destructor TRALChatOutItem.Destroy;
begin
  Message.Free;
  Waiter.Free;
  inherited Destroy;
end;

{ TRALChatOutConv }

constructor TRALChatOutConv.Create(const AKey: string; AHash: Cardinal);
begin
  inherited Create;
  FItems := TList.Create;
  Key := AKey;
  Hash := AHash;
end;

destructor TRALChatOutConv.Destroy;
begin
  FItems.Free;
  inherited Destroy;
end;

procedure TRALChatOutConv.Add(AItem: TRALChatOutItem);
begin
  FItems.Add(AItem);
end;

function TRALChatOutConv.Count: Integer;
begin
  Result := FItems.Count - FHead;
end;

procedure TRALChatOutConv.Drop;
var
  vIdx: Integer;
begin
  Inc(FHead);
  // the room of the items gone is taken back once it is half the list
  if FHead * 2 >= FItems.Count then
  begin
    for vIdx := FHead to FItems.Count - 1 do
      FItems[vIdx - FHead] := FItems[vIdx];
    FItems.Count := FItems.Count - FHead;
    FHead := 0;
  end;
end;

function TRALChatOutConv.First: TRALChatOutItem;
begin
  Result := TRALChatOutItem(FItems[FHead]);
end;

{ TRALChatOutHeap }

constructor TRALChatOutHeap.Create(ABySeq: Boolean);
begin
  inherited Create;
  FBySeq := ABySeq;
end;

function TRALChatOutHeap.Before(A, B: TRALChatOutConv): Boolean;
begin
  if (not FBySeq) and (A.At <> B.At) then
    Result := A.At < B.At
  else
    Result := A.First.Seq < B.First.Seq;
end;

procedure TRALChatOutHeap.Clear;
begin
  FCount := 0;
end;

function TRALChatOutHeap.Pop: TRALChatOutConv;
begin
  if FCount = 0 then
  begin
    Result := nil;
    Exit;
  end;
  Result := FItems[0];
  Dec(FCount);
  if FCount > 0 then
  begin
    FItems[0] := FItems[FCount];
    SiftDown(0);
  end;
  FItems[FCount] := nil;
end;

procedure TRALChatOutHeap.Push(AConv: TRALChatOutConv);
begin
  if FCount = Length(FItems) then
    if FCount < 16 then
      SetLength(FItems, 16)
    else
      SetLength(FItems, FCount * 2);
  FItems[FCount] := AConv;
  Inc(FCount);
  SiftUp(FCount - 1);
end;

procedure TRALChatOutHeap.SiftDown(AIndex: Integer);
var
  vChild: Integer;
  vConv: TRALChatOutConv;
begin
  vConv := FItems[AIndex];
  while True do
  begin
    vChild := AIndex * 2 + 1;
    if vChild >= FCount then
      Break;
    if (vChild + 1 < FCount) and Before(FItems[vChild + 1], FItems[vChild]) then
      Inc(vChild);
    if not Before(FItems[vChild], vConv) then
      Break;
    FItems[AIndex] := FItems[vChild];
    AIndex := vChild;
  end;
  FItems[AIndex] := vConv;
end;

procedure TRALChatOutHeap.SiftUp(AIndex: Integer);
var
  vParent: Integer;
  vConv: TRALChatOutConv;
begin
  vConv := FItems[AIndex];
  while AIndex > 0 do
  begin
    vParent := (AIndex - 1) div 2;
    if not Before(vConv, FItems[vParent]) then
      Break;
    FItems[AIndex] := FItems[vParent];
    AIndex := vParent;
  end;
  FItems[AIndex] := vConv;
end;

function TRALChatOutHeap.Top: TRALChatOutConv;
begin
  if FCount = 0 then
    Result := nil
  else
    Result := FItems[0];
end;

{ TRALChatOutbox }

/// Orders two items by their place in the queue.
function CompareSeq(AItem1, AItem2: Pointer): Integer;
begin
  if TRALChatOutItem(AItem1).Seq < TRALChatOutItem(AItem2).Seq then
    Result := -1
  else if TRALChatOutItem(AItem1).Seq > TRALChatOutItem(AItem2).Seq then
    Result := 1
  else
    Result := 0;
end;

constructor TRALChatOutbox.Create(AChannel: TRALChatChannel);
begin
  inherited Create;
  FChannel := AChannel;
  FMaxPending := cRALChatMaxQueued;
  FLimiter := TRALChatLimiter.Create;
  FLock := TCriticalSection.Create;
  FReady := TRALChatOutHeap.Create(True);
  FWaiting := TRALChatOutHeap.Create(False);
  FWake := TEvent.Create(nil, False, False, '');
end;

destructor TRALChatOutbox.Destroy;
begin
  Stop;
  FWake.Free;
  FWaiting.Free;
  FReady.Free;
  FLock.Free;
  FLimiter.Free;
  inherited Destroy;
end;

procedure TRALChatOutbox.Add(AItem: TRALChatOutItem);
var
  vConv: TRALChatOutConv;
begin
  FLock.Enter;
  try
    if FStopped then
    begin
      AItem.Free;
      raise ERALChatError.CreateFmt(emChatOutboxStopped, [string(FChannel.ChannelName)]);
    end;
    if (FMaxPending > 0) and (FCount >= FMaxPending) then
    begin
      AItem.Free;
      raise ERALChatError.CreateFmt(emChatOutboxFull, [string(FChannel.ChannelName), FMaxPending]);
    end;
    AItem.Seq := FNextSeq;
    Inc(FNextSeq);
    vConv := ConvOf(AItem.ChatKey, True);
    vConv.Add(AItem);
    // a conversation that waited already keeps its first item and its place
    if vConv.Count = 1 then
      FWaiting.Push(vConv);
    Inc(FCount);
    if FThread = nil then
      FThread := TRALChatOutThread.Create(Self);
  finally
    FLock.Leave;
  end;
  FWake.SetEvent;
end;

function TRALChatOutbox.ConvAt(AConv: TRALChatOutConv; ANow: Int64RAL): Int64RAL;
var
  vItem: TRALChatOutItem;
begin
  vItem := AConv.First;
  Result := FLimiter.ChatAt(vItem.ChatKey, vItem.PairKey, ANow);
  if vItem.NotBefore > Result then
    Result := vItem.NotBefore;
end;

function TRALChatOutbox.ConvOf(const AKey: string; ACreate: Boolean): TRALChatOutConv;
var
  vHash: Cardinal;
  vOld: TRALChatOutConvs;
  vIdx: Integer;
  vConv, vNext: TRALChatOutConv;
begin
  // keyed: the chat ids may come from the webhook, so nobody picks the chain
  vHash := RALKeyedHash(Pointer(AKey), Length(AKey) * SizeOf(Char), False);
  Result := nil;
  if Length(FConvs) > 0 then
  begin
    Result := FConvs[vHash and Cardinal(Length(FConvs) - 1)];
    while (Result <> nil) and ((Result.Hash <> vHash) or (Result.Key <> AKey)) do
      Result := Result.Next;
  end;
  if (Result <> nil) or not ACreate then
    Exit;
  if FConvCount >= Length(FConvs) then
  begin
    // the table doubles at one conversation a bucket
    vOld := FConvs;
    FConvs := nil;
    if Length(vOld) = 0 then
      SetLength(FConvs, 64)
    else
      SetLength(FConvs, Length(vOld) * 2);
    for vIdx := 0 to Length(vOld) - 1 do
    begin
      vConv := vOld[vIdx];
      while vConv <> nil do
      begin
        vNext := vConv.Next;
        vConv.Next := FConvs[vConv.Hash and Cardinal(Length(FConvs) - 1)];
        FConvs[vConv.Hash and Cardinal(Length(FConvs) - 1)] := vConv;
        vConv := vNext;
      end;
    end;
  end;
  Result := TRALChatOutConv.Create(AKey, vHash);
  vIdx := Integer(vHash and Cardinal(Length(FConvs) - 1));
  Result.Next := FConvs[vIdx];
  FConvs[vIdx] := Result;
  Inc(FConvCount);
end;

procedure TRALChatOutbox.DropConv(AConv: TRALChatOutConv);
var
  vIdx: Integer;
  vConv: TRALChatOutConv;
begin
  vIdx := Integer(AConv.Hash and Cardinal(Length(FConvs) - 1));
  if FConvs[vIdx] = AConv then
    FConvs[vIdx] := AConv.Next
  else
  begin
    vConv := FConvs[vIdx];
    while vConv.Next <> AConv do
      vConv := vConv.Next;
    vConv.Next := AConv.Next;
  end;
  Dec(FConvCount);
  AConv.Free;
end;

procedure TRALChatOutbox.Enqueue(AKind: TRALChatOutKind; AMessage: TRALChatMessage;
  const ATargetId: StringRAL);
begin
  Add(NewItem(AKind, AMessage, ATargetId));
end;

function TRALChatOutbox.Mask(const AText: StringRAL): StringRAL;
var
  vToken: StringRAL;
begin
  Result := AText;
  vToken := '';
  try
    vToken := FChannel.GetToken;
  except
    // no token: nothing to hide
  end;
  if Length(vToken) >= 4 then
    Result := StringRAL(StringReplace(string(Result), string(vToken), '***', [rfReplaceAll]));
end;

function TRALChatOutbox.NewItem(AKind: TRALChatOutKind; AMessage: TRALChatMessage;
  const ATargetId: StringRAL): TRALChatOutItem;
begin
  Result := TRALChatOutItem.Create;
  Result.Kind := AKind;
  Result.Message := AMessage;
  Result.TargetId := ATargetId;
  Result.ChatKey := string(AMessage.Chat.Id);
  Result.PairKey := string(FChannel.PairOf(AMessage));
end;

function TRALChatOutbox.Now: Int64RAL;
begin
  if Assigned(FClock) then
    Result := FClock()
  else
    Result := RALTickMicro div 1000;
end;

function TRALChatOutbox.Pending: Integer;
begin
  FLock.Enter;
  try
    Result := FCount;
  finally
    FLock.Leave;
  end;
end;

procedure TRALChatOutbox.Process(AItem: TRALChatOutItem);
var
  vResult: TRALChatSendResult;
  vNow: Int64RAL;
  vWait: Int64RAL;
  vFinal: Boolean;
  vFree: Boolean;
  vConv: TRALChatOutConv;
begin
  vResult.Ok := False;
  vResult.MessageId := '';
  vResult.Transient := False;
  vResult.RetryAfterMs := 0;
  vResult.RetryScope := rsChannel;
  vResult.ErrorText := '';
  vResult.Info := '';
  try
    FChannel.Deliver(AItem.Kind, AItem.Message, AItem.TargetId, vResult);
  except
    on E: Exception do
    begin
      vResult.Ok := False;
      vResult.Transient := True;
      vResult.ErrorText := StringRAL(E.ClassName + ': ' + E.Message);
    end;
  end;
  vResult.ErrorText := Mask(vResult.ErrorText);
  vNow := Now;
  vFinal := True;
  vFree := False;
  FLock.Enter;
  try
    // the item is the first of its conversation, which stays while it waits
    vConv := ConvOf(AItem.ChatKey, False);
    if (not vResult.Ok) and vResult.Transient and (AItem.Attempts < FChannel.MaxRetries) and
       not FStopped then
    begin
      Inc(AItem.Attempts);
      vWait := FChannel.RetryBase;
      if AItem.Attempts > 1 then
        vWait := vWait shl (AItem.Attempts - 1);
      if (vWait > FChannel.RetryMax) or (vWait <= 0) then
        vWait := FChannel.RetryMax;
      if vResult.RetryAfterMs > vWait then
        vWait := vResult.RetryAfterMs;
      if vResult.RetryAfterMs > 0 then
        if vResult.RetryScope = rsChannel then
          FLimiter.BlockAll(vNow + vResult.RetryAfterMs)
        else
          FLimiter.BlockChat(AItem.ChatKey, vNow + vResult.RetryAfterMs);
      AItem.NotBefore := vNow + vWait;
      vFinal := False;
      vConv.At := AItem.NotBefore;
    end
    else
    begin
      vConv.Drop;
      Dec(FCount);
      AItem.Result := vResult;
      vConv.At := 0;
    end;
    vConv.Busy := False;
    if vConv.Count > 0 then
      FWaiting.Push(vConv)
    else
      DropConv(vConv);
  finally
    FLock.Leave;
  end;
  if not vFinal then
    Exit;
  if Assigned(FOnDone) then
    try
      FOnDone(FChannel, AItem.Kind, AItem.Message, vResult, AItem.Attempts);
    except
      // the application's event must not stop the delivery thread
    end;
  FLock.Enter;
  try
    if (AItem.Waiter <> nil) and not AItem.Abandoned then
    begin
      AItem.Done := True;
      AItem.Waiter.SetEvent;
    end
    else
      vFree := True;
  finally
    FLock.Leave;
  end;
  if vFree then
    AItem.Free;
end;

procedure TRALChatOutbox.Requeue;
var
  vIdx: Integer;
  vConv: TRALChatOutConv;
begin
  FReady.Clear;
  FWaiting.Clear;
  for vIdx := 0 to Length(FConvs) - 1 do
  begin
    vConv := FConvs[vIdx];
    while vConv <> nil do
    begin
      if not vConv.Busy then
      begin
        vConv.At := 0;
        FWaiting.Push(vConv);
      end;
      vConv := vConv.Next;
    end;
  end;
end;

procedure TRALChatOutbox.Run;
var
  vConv, vBest: TRALChatOutConv;
  vItem: TRALChatOutItem;
  vAt, vBestAt, vGo, vNow: Int64RAL;
  vWaitMs, vLast: Int64RAL;
  vFromReady: Boolean;
begin
  vLast := 0;
  { The next to go is the conversation whose first item may go soonest, ties to the
    one queued first; the channel's levels (vGo) hold every one alike. Keys only
    ever fall behind the truth (a pair's bucket another conversation used), so a
    conversation is judged again when taken and put back when it cannot go yet. }
  while True do
  begin
    vItem := nil;
    vWaitMs := 1000;
    FLock.Enter;
    try
      if FStopped then
        Break;
      vNow := Now;
      // new rates, or a clock set back (a test's): every key is judged again
      if FLimiter.Configure(FChannel.Rates) or (vNow < vLast) then
        Requeue;
      vLast := vNow;
      vGo := FLimiter.GlobalAt(vNow);
      // the ones that may go by the time the channel may, to the ready heap
      vConv := FWaiting.Top;
      while (vConv <> nil) and (vConv.At <= vGo) do
      begin
        FWaiting.Pop;
        vConv.At := ConvAt(vConv, vNow);
        if vConv.At <= vGo then
          FReady.Push(vConv)
        else
          FWaiting.Push(vConv);
        vConv := FWaiting.Top;
      end;
      vBest := nil;
      vBestAt := 0;
      vConv := FReady.Top;
      while vConv <> nil do
      begin
        vAt := ConvAt(vConv, vNow);
        if vAt <= vGo then
        begin
          vBest := vConv;
          vBestAt := vGo;
          Break;
        end;
        FReady.Pop;
        vConv.At := vAt;
        FWaiting.Push(vConv);
        vConv := FReady.Top;
      end;
      vFromReady := vBest <> nil;
      if vBest = nil then
      begin
        // none before the channel's levels: the soonest of the others
        vConv := FWaiting.Top;
        while vConv <> nil do
        begin
          vAt := ConvAt(vConv, vNow);
          // a key a little ahead of the truth (a clock set back) is taken as it is
          if vAt <= vConv.At then
          begin
            vBest := vConv;
            vBestAt := vAt;
            if vGo > vBestAt then
              vBestAt := vGo;
            Break;
          end;
          FWaiting.Pop;
          vConv.At := vAt;
          FWaiting.Push(vConv);
          vConv := FWaiting.Top;
        end;
      end;
      if (vBest <> nil) and (vBestAt <= vNow) then
      begin
        // vBest is the top of the heap it came from
        if vFromReady then
          FReady.Pop
        else
          FWaiting.Pop;
        vBest.Busy := True;
        vItem := vBest.First;
        FLimiter.Take(vItem.ChatKey, vItem.PairKey, vNow);
      end
      else if vBest <> nil then
        vWaitMs := vBestAt - vNow;
    finally
      FLock.Leave;
    end;
    if vItem <> nil then
      Process(vItem)
    else
    begin
      if vWaitMs > 1000 then
        vWaitMs := 1000;
      if vWaitMs < 1 then
        vWaitMs := 1;
      FWake.WaitFor(Cardinal(vWaitMs));
    end;
  end;
end;

function TRALChatOutbox.SendWait(AKind: TRALChatOutKind; AMessage: TRALChatMessage;
  const ATargetId: StringRAL; ATimeoutMs: Integer; out AResult: TRALChatSendResult): Boolean;
var
  vItem: TRALChatOutItem;
begin
  AResult.Ok := False;
  AResult.MessageId := '';
  AResult.Transient := False;
  AResult.RetryAfterMs := 0;
  AResult.RetryScope := rsChannel;
  AResult.ErrorText := '';
  AResult.Info := '';
  vItem := NewItem(AKind, AMessage, ATargetId);
  vItem.Waiter := TEvent.Create(nil, True, False, '');
  Add(vItem);
  vItem.Waiter.WaitFor(Cardinal(ATimeoutMs));
  FLock.Enter;
  try
    Result := vItem.Done;
    if Result then
      AResult := vItem.Result
    else
      vItem.Abandoned := True;
  finally
    FLock.Leave;
  end;
  if Result then
    vItem.Free;
end;

procedure TRALChatOutbox.Stop;
var
  vThread: TRALChatOutThread;
  vIdx: Integer;
  vItem: TRALChatOutItem;
  vResult: TRALChatSendResult;
  vEnded: TList;
  vConv: TRALChatOutConv;
begin
  FLock.Enter;
  try
    FStopped := True;
    vThread := FThread;
    FThread := nil;
  finally
    FLock.Leave;
  end;
  if vThread <> nil then
  begin
    vThread.Terminate;
    FWake.SetEvent;
    vThread.WaitFor;
    vThread.Free;
  end;
  // what never went fails, in queue order; waiters are released
  vResult.Ok := False;
  vResult.MessageId := '';
  vResult.Transient := False;
  vResult.RetryAfterMs := 0;
  vResult.RetryScope := rsChannel;
  vResult.Info := '';
  vResult.ErrorText := StringRAL(Format(emChatOutboxStopped, [string(FChannel.ChannelName)]));
  vEnded := TList.Create;
  try
    FLock.Enter;
    try
      for vIdx := 0 to Length(FConvs) - 1 do
        while FConvs[vIdx] <> nil do
        begin
          vConv := FConvs[vIdx];
          FConvs[vIdx] := vConv.Next;
          while vConv.Count > 0 do
          begin
            vEnded.Add(vConv.First);
            vConv.Drop;
          end;
          vConv.Free;
        end;
      FConvCount := 0;
      FReady.Clear;
      FWaiting.Clear;
      FCount := 0;
    finally
      FLock.Leave;
    end;
    vEnded.Sort(CompareSeq);
    for vIdx := 0 to vEnded.Count - 1 do
    begin
      vItem := TRALChatOutItem(vEnded[vIdx]);
      vItem.Result := vResult;
      if Assigned(FOnDone) then
        try
          FOnDone(FChannel, vItem.Kind, vItem.Message, vResult, vItem.Attempts);
        except
          // the application's event must not break the stop
        end;
      FLock.Enter;
      try
        if (vItem.Waiter <> nil) and not vItem.Abandoned then
        begin
          vItem.Done := True;
          vItem.Waiter.SetEvent;
          vItem := nil;
        end;
      finally
        FLock.Leave;
      end;
      vItem.Free;
    end;
  finally
    vEnded.Free;
  end;
end;

end.
