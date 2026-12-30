{ The journal of the MQTT broker: persistent sessions (with their user), their
  subscriptions, the QoS 2 identifiers they received and did not release, the
  messages waiting for them or in flight, and the retained messages, kept in a
  file of appended records (each with its CRC) and replayed at start. A message
  for many sessions is written once, and each session refers to it. Writes are
  grouped: under its lock the broker seals the records (Flush), and outside it,
  before it acknowledges, Sync writes everything sealed in one write that, with
  SyncWrites, reaches the disk (D17) - one write and one flush serve every
  connection waiting (group commit). Nothing of the state is kept in memory
  between the start and the next one: the file grows until a thread of its own
  replays it into a second file, flushed, which then takes its place in one
  step (RALMQTTReplaceFile), so the broker's lock never waits for the whole
  state and a failure anywhere leaves a whole journal. }
unit RALMQTTBrokerStore;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE OBJFPC}{$H+}
{$ENDIF}
{$IFDEF DELPHIXE3UP}
  {$ZEROBASEDSTRINGS OFF}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALMQTTTypes, RALMQTTStore;

type
  /// Bytes kept as an object of a list.
  TRALMQTTJournalBytes = class
  public
    /// The bytes.
    Data: TBytes;
  end;

  /// A subscription in the journal.
  TRALMQTTJournalSub = class
  public
    { The subscription options byte (QoS, No Local, Retain As Published, Retain
      Handling). }
    Options: Byte;
    /// Subscription Identifier.
    SubId: Cardinal;
  end;

  /// A message kept once for every session it waits for.
  TRALMQTTJournalData = class
  public
    /// The message as stored (a 5.0 PUBLISH).
    Data: TBytes;
    /// Journal identifier of the message.
    Id: Int64RAL;
    /// A delivery refers to it (Purge).
    Live: boolean;
  end;

  /// A delivery of a message to a session in the journal.
  TRALMQTTJournalMessage = class
  public
    /// TRALMQTTJournalData.Id of the message.
    DataId: Int64RAL;
    /// Journal identifier of the delivery.
    Id: Int64RAL;
    /// Packet identifier it was sent with; 0 when not yet sent.
    PacketId: Word;
    /// QoS of the delivery.
    QoS: Byte;
    /// PUBREL was sent (QoS 2).
    Released: boolean;
    /// Retain flag of the delivery.
    Retain: boolean;
  end;

  /// A session in the journal.
  TRALMQTTJournalSession = class
  public
    /// Client identifier.
    ClientID: StringRAL;
    /// Session Expiry Interval, in seconds.
    Expiry: Cardinal;
    { The journal says whose the session is (User); a journal written before
      that keeps none, and the session is then the first user's who claims it }
    HasUser: boolean;
    /// QoS 2 packet identifiers received and not released.
    Incoming: TList;
    /// TRALMQTTJournalMessage, in order.
    Messages: TList;
    /// Filters, with a TRALMQTTJournalSub each.
    Subs: TStringList;
    /// User that owns the session (when HasUser).
    User: StringRAL;
    /// Protocol level of the session.
    Version: Byte;

    constructor Create;
    destructor Destroy; override;

    /// Position of the delivery AId, or -1.
    function FindMessage(AId: Int64RAL): IntegerRAL;
  end;

  { The state a journal holds, as replaying its records gives it: what the
    broker reads at start (TRALMQTTBrokerJournal.TakeState) and what a
    compaction writes again }
  TRALMQTTJournalState = class
  private
    /// Applies a record of AKind with ALength bytes at AData.
    procedure Apply(AKind: Byte; AData: PByte; ALength: IntegerRAL);
    /// Drops the messages no delivery refers to.
    procedure Purge;
    /// Session AClientID; ACreate makes it when missing.
    function Session(const AClientID: StringRAL; ACreate: boolean): TRALMQTTJournalSession;
    /// Writes the state as records at the end of AStream.
    procedure WriteTo(AStream: TStream);
  public
    /// TRALMQTTJournalData, by Id.
    Datas: TList;
    /// Identifier after the highest one used.
    NextId: Int64RAL;
    /// Retained messages by topic, with a TRALMQTTJournalBytes each.
    Retained: TStringList;
    /// TRALMQTTJournalSession by client identifier.
    Sessions: TStringList;

    constructor Create;
    destructor Destroy; override;

    /// Position in Datas of the message AId, or -1.
    function FindData(AId: Int64RAL): IntegerRAL;
  end;

  { The journal. Its record methods are called under the broker's lock and
    write into memory; Flush, under that lock too, seals them for the file and
    gives a ticket. Sync, outside the lock, writes what was sealed and flushes
    it to the disk: the file is never touched under the broker's lock (on NTFS
    a write waits for a flush of the same file). A compaction runs on a thread
    of its own and is swapped in by a later Sync }
  TRALMQTTBrokerJournal = class
  private
    /// Records being made, until Flush seals them; under the broker's lock.
    FBuffer: TMemoryStream;
    /// The journal is being freed: no compaction starts.
    FClosing: boolean;
    /// File size from which the next compaction starts.
    FCompactAt: Int64RAL;
    /// The compaction running, or done and waiting for its swap; nil when none.
    FCompactor: TThread;
    { End of the last whole record in the file: writes go there, over what a
      write that failed left; under FFileLock }
    FEnd: Int64RAL;
    /// Guards FStream and FEnd between Sync and the compactor, which reads them.
    FFileLock: TCriticalSection;
    FFileName: string;
    /// Identifier of the next message or delivery.
    FNextId: Int64RAL;
    /// Records sealed by Flush, not written yet; under FPendLock.
    FPending: TMemoryStream;
    /// Guards FPending and FSealed; held for nothing else, taken last.
    FPendLock: TCriticalSection;
    /// Flushes that sealed records, counted: the tickets; under FPendLock.
    FSealed: Int64RAL;
    /// What Load read, until TakeState.
    FState: TRALMQTTJournalState;
    /// The open journal file; nil after an opening that failed.
    FStream: TFileStream;
    { The last ticket written to the file (and to the disk with SyncWrites);
      under FSyncLock }
    FSynced: Int64RAL;
    { Held by the Sync that writes and flushes, so one write serves the
      threads waiting behind it; taken before FFileLock and FPendLock }
    FSyncLock: TCriticalSection;
    /// Sync waits for the records to reach the disk.
    FSyncWrites: boolean;
    /// The records a Sync writes now; under FSyncLock.
    FWriting: TMemoryStream;

    /// Adds a record of AKind (with the fields Put* wrote after Start) to FBuffer.
    procedure Finish(AStart: Int64RAL);
    { Swaps a finished compaction in, or starts one; under FSyncLock and
      FFileLock. Raises nothing: a compaction that fails leaves the journal in
      the file it has }
    procedure CompactStep;
    /// Reads the journal into FState, stopping at the first damaged record.
    procedure Load;
    { Opens the journal file as FStream; raises with emMQTTStoreLocked when
      another process holds it }
    procedure OpenFile;
    /// Appends a string (length and UTF-8) to FBuffer.
    procedure PutString(const AValue: StringRAL);
    /// Appends ALength bytes at AData to FBuffer.
    procedure PutRaw(AData: Pointer; ALength: IntegerRAL);
    /// Appends a 16, 32 or 64-bit integer, big endian, to FBuffer.
    procedure PutWord(AValue: Word);
    procedure PutCardinal(AValue: Cardinal);
    procedure PutInt64(AValue: Int64RAL);
    { Reads ACount bytes of the journal file at APosition into ABuffer, under
      FFileLock; the bytes read }
    function ReadAt(APosition: Int64RAL; var ABuffer; ACount: IntegerRAL): IntegerRAL;
    { Replays the records of the file from AFrom to ATo into AState; AGood is
      where the last whole record ends. False when AThread was told to stop }
    function Replay(AState: TRALMQTTJournalState; AFrom, ATo: Int64RAL;
      out AGood: Int64RAL; AThread: TThread): boolean;
    /// Starts a record of AKind in FBuffer; its position, for Finish.
    function Start(AKind: Byte): Int64RAL;
    { Writes AState into the file AFileName + '.new' (flushed) and puts it in the
      place of the journal, reopened; False when anything failed (the journal
      is then as it was) }
    function WriteCompacted(AState: TRALMQTTJournalState): boolean;
  public
    { Opens (or creates) AFileName and replays it, compacted; locked against a
      second broker }
    constructor CreateFile(const AFileName: string; ASyncWrites: boolean);
    destructor Destroy; override;

    /// A message kept once for the sessions it goes to; its journal identifier.
    function DataPut(const AData: TBytes): Int64RAL;
    { Seals what was recorded since the last flush for the file, in memory
      (under the broker's lock, in the order of the records); the ticket of
      what it sealed, for Sync, 0 when there was nothing }
    function Flush: Int64RAL;
    /// A QoS 2 packet identifier the session received.
    procedure InAdd(const AClientID: StringRAL; APacketId: Word);
    /// That identifier released (PUBREL).
    procedure InDel(const AClientID: StringRAL; APacketId: Word);
    /// The delivery is done with.
    procedure OutDone(const AClientID: StringRAL; AId: Int64RAL);
    { The message ADataId (DataPut) queued for a session; the identifier of
      the delivery }
    function OutPut(const AClientID: StringRAL; ADataId: Int64RAL; AQoS: Byte;
      ARetain: boolean): Int64RAL;
    /// Its PUBREC came.
    procedure OutReleased(const AClientID: StringRAL; AId: Int64RAL);
    /// The message went out with APacketId.
    procedure OutSent(const AClientID: StringRAL; AId: Int64RAL; APacketId: Word);
    /// A retained message removed.
    procedure RetainedDel(const ATopic: StringRAL);
    /// A retained message, stored or replaced.
    procedure RetainedPut(const ATopic: StringRAL; const AData: TBytes);
    /// The session is gone.
    procedure SessionDel(const AClientID: StringRAL);
    /// A persistent session of AUser, created or updated.
    procedure SessionPut(const AClientID: StringRAL; AExpiry: Cardinal; AVersion: TRALMQTTVersion;
      const AUser: StringRAL);
    /// A subscription dropped.
    procedure SubDel(const AClientID, AFilter: StringRAL);
    /// A subscription, added or replaced.
    procedure SubPut(const AClientID, AFilter: StringRAL; AOptions: Byte; ASubId: Cardinal);
    { Returns once what Flush sealed up to ATicket is written to the file (and
      to the disk, with SyncWrites), and swaps a compaction in; nothing for a
      ticket 0. Called outside the broker's lock: one write and one flush serve
      every thread waiting (group commit). Raises when the file cannot be
      written (the records wait for the next Sync) }
    procedure Sync(ATicket: Int64RAL);
    /// Sync of everything sealed until now (the broker's timer, the end).
    procedure SyncAll;
    { What the journal held when it was opened, once: the caller frees it (nil
      on a second call) }
    function TakeState: TRALMQTTJournalState;

    /// The file.
    property FileName: string read FFileName;
  end;

implementation

const
  /// First bytes of a journal file; '01' is read too (no message records, no users).
  cMagic: array[0..7] of AnsiChar = ('R', 'A', 'L', 'M', 'Q', 'B', '0', '2');
  /// Bytes of cMagic.
  cHeader = 8;
  /// Record: a session created or changed.
  cSessionPut = 1;
  /// Record: a session ended.
  cSessionDel = 2;
  /// Record: a subscription added.
  cSubPut = 3;
  /// Record: a subscription removed.
  cSubDel = 4;
  /// Record (journals '01'): a message queued for a session, with its bytes.
  cOutPut = 5;
  /// Record: a queued message sent with its packet identifier.
  cOutSent = 6;
  /// Record: a QoS 2 message released (PUBREL sent).
  cOutReleased = 7;
  /// Record: a queued message done.
  cOutDone = 8;
  /// Record: a retained message set.
  cRetainedPut = 9;
  /// Record: a retained message cleared.
  cRetainedDel = 10;
  /// Record: a message kept once.
  cDataPut = 11;
  /// Record: a message (cDataPut) queued for a session.
  cOutRef = 12;
  /// Record: a QoS 2 packet identifier received.
  cInAdd = 13;
  /// Record: that identifier released.
  cInDel = 14;
  /// Journal size from which a compaction is considered.
  cCompactAbove = 4 * 1024 * 1024;
  /// Largest record read; a bigger length is damage.
  cMaxRecord = 300 * 1024 * 1024;
  /// Bytes read or written at a time by a compaction.
  cChunk = 1024 * 1024;
  /// What a compaction copies of what was written meanwhile before its swap.
  cCatchUp = 64 * 1024;
  /// Suffix of the file a compaction writes.
  cNewSuffix = '.new';

type
  /// Reading the fields of a record in place.
  TRALMQTTRecordReader = record
    /// Next byte.
    Data: PByte;
    /// Bytes left.
    Left: IntegerRAL;
  end;

  { The compaction of a journal: replays the file up to Cut into a state of
    its own, writes it into the '.new' file, then copies what was written
    meanwhile; the journal's Sync swaps the files }
  TRALMQTTJournalCompactor = class(TThread)
  private
    /// Bytes of the journal file the '.new' file holds (from cHeader).
    FCopied: Int64RAL;
    /// File size it compacts up to.
    FCut: Int64RAL;
    /// Done (FFailed tells how); set under the journal's FFileLock.
    FDone: boolean;
    /// Something failed: the '.new' file is gone, the journal untouched.
    FFailed: boolean;
    FJournal: TRALMQTTBrokerJournal;
    /// The '.new' file, open until the swap.
    FNew: TFileStream;
  protected
    procedure Execute; override;
  public
    constructor Create(AJournal: TRALMQTTBrokerJournal; ACut: Int64RAL);
    destructor Destroy; override;
  end;

{ ---- reading records ---- }

/// Reads a byte; raises at the end.
function ReadByte(var AReader: TRALMQTTRecordReader): Byte;
begin
  if AReader.Left < 1 then
    raise EReadError.Create(emMQTTTruncated);
  Result := AReader.Data^;
  Inc(AReader.Data);
  Dec(AReader.Left);
end;

function ReadWord(var AReader: TRALMQTTRecordReader): Word;
begin
  Result := Word(ReadByte(AReader)) shl 8;
  Result := Result or ReadByte(AReader);
end;

function ReadCardinal(var AReader: TRALMQTTRecordReader): Cardinal;
begin
  Result := Cardinal(ReadWord(AReader)) shl 16;
  Result := Result or ReadWord(AReader);
end;

function ReadInt64(var AReader: TRALMQTTRecordReader): Int64RAL;
begin
  Result := Int64RAL(ReadCardinal(AReader)) shl 32;
  Result := Result or ReadCardinal(AReader);
end;

function ReadString(var AReader: TRALMQTTRecordReader): StringRAL;
var
  vLen: IntegerRAL;
begin
  Result := '';
  vLen := ReadWord(AReader);
  if vLen > AReader.Left then
    raise EReadError.Create(emMQTTTruncated);
  SetLength(Result, vLen);
  if vLen > 0 then
    Move(AReader.Data^, Pointer(Result)^, vLen);
  Inc(AReader.Data, vLen);
  Dec(AReader.Left, vLen);
end;

/// The bytes left, copied.
function ReadRest(var AReader: TRALMQTTRecordReader): TBytes;
begin
  Result := nil;
  SetLength(Result, AReader.Left);
  if AReader.Left > 0 then
    Move(AReader.Data^, Result[0], AReader.Left);
  Inc(AReader.Data, AReader.Left);
  AReader.Left := 0;
end;

{ ---- writing records (the state of a compaction) ---- }

/// A record being built in AStream: kind first, length and CRC at Finish.
function StartRecord(AStream: TMemoryStream; AKind: Byte): Int64RAL;
var
  vHead: array[0..8] of Byte;
begin
  Result := AStream.Size;
  FillChar(vHead, SizeOf(vHead), 0);
  vHead[8] := AKind;
  AStream.Seek(0, soEnd);
  AStream.WriteBuffer(vHead[0], 9);
end;

/// Puts the length and CRC of the record that starts at AStart of AStream.
procedure FinishRecord(AStream: TMemoryStream; AStart: Int64RAL);
var
  vData: PByte;
  vLen: IntegerRAL;
  vCRC: Cardinal;
begin
  vData := PByte(AStream.Memory);
  Inc(vData, AStart);
  vLen := IntegerRAL(AStream.Size - AStart - 8);
  vCRC := RALMQTTCRC32(PByte(PAnsiChar(vData) + 8), vLen);
  vData[0] := Byte(vLen shr 24);
  vData[1] := Byte(vLen shr 16);
  vData[2] := Byte(vLen shr 8);
  vData[3] := Byte(vLen);
  vData[4] := Byte(vCRC shr 24);
  vData[5] := Byte(vCRC shr 16);
  vData[6] := Byte(vCRC shr 8);
  vData[7] := Byte(vCRC);
end;

procedure WriteWordTo(AStream: TStream; AValue: Word);
var
  vBytes: array[0..1] of Byte;
begin
  vBytes[0] := Byte(AValue shr 8);
  vBytes[1] := Byte(AValue);
  AStream.WriteBuffer(vBytes[0], 2);
end;

procedure WriteCardinalTo(AStream: TStream; AValue: Cardinal);
begin
  WriteWordTo(AStream, Word(AValue shr 16));
  WriteWordTo(AStream, Word(AValue));
end;

procedure WriteInt64To(AStream: TStream; AValue: Int64RAL);
begin
  WriteCardinalTo(AStream, Cardinal(AValue shr 32));
  WriteCardinalTo(AStream, Cardinal(AValue and $FFFFFFFF));
end;

procedure WriteStringTo(AStream: TStream; const AValue: StringRAL);
begin
  WriteWordTo(AStream, Word(Length(AValue)));
  if AValue <> '' then
    AStream.WriteBuffer(Pointer(AValue)^, Length(AValue));
end;

procedure WriteBytesTo(AStream: TStream; const AValue: TBytes);
begin
  if AValue <> nil then
    AStream.WriteBuffer(AValue[0], Length(AValue));
end;

/// A record of AKind with AClientID and AId (the delivery records).
procedure WriteIdRecord(AStream: TMemoryStream; AKind: Byte; const AClientID: StringRAL;
  AId: Int64RAL);
var
  vStart: Int64RAL;
begin
  vStart := StartRecord(AStream, AKind);
  WriteStringTo(AStream, AClientID);
  WriteInt64To(AStream, AId);
  FinishRecord(AStream, vStart);
end;

{ TRALMQTTJournalSession }

constructor TRALMQTTJournalSession.Create;
begin
  inherited Create;
  Subs := TRALMQTTStringList.Create;
  Messages := TList.Create;
  Incoming := TList.Create;
end;

destructor TRALMQTTJournalSession.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to Subs.Count - 1 do
    Subs.Objects[vInt].Free;
  for vInt := 0 to Messages.Count - 1 do
    TObject(Messages[vInt]).Free;
  FreeAndNil(Subs);
  FreeAndNil(Messages);
  FreeAndNil(Incoming);
  inherited Destroy;
end;

function TRALMQTTJournalSession.FindMessage(AId: Int64RAL): IntegerRAL;
var
  vLow, vHigh, vMid: IntegerRAL;
begin
  // ids grow, so the list is sorted by them
  vLow := 0;
  vHigh := Messages.Count - 1;
  while vLow <= vHigh do
  begin
    vMid := (vLow + vHigh) div 2;
    if TRALMQTTJournalMessage(Messages[vMid]).Id = AId then
    begin
      Result := vMid;
      Exit;
    end;
    if TRALMQTTJournalMessage(Messages[vMid]).Id < AId then
      vLow := vMid + 1
    else
      vHigh := vMid - 1;
  end;
  Result := -1;
end;

{ TRALMQTTJournalState }

constructor TRALMQTTJournalState.Create;
begin
  inherited Create;
  Datas := TList.Create;
  Sessions := TRALMQTTStringList.Create;
  Retained := TRALMQTTStringList.Create;
  NextId := 1;
end;

destructor TRALMQTTJournalState.Destroy;
var
  vInt: IntegerRAL;
begin
  if Datas <> nil then
    for vInt := 0 to Datas.Count - 1 do
      TObject(Datas[vInt]).Free;
  if Sessions <> nil then
    for vInt := 0 to Sessions.Count - 1 do
      Sessions.Objects[vInt].Free;
  if Retained <> nil then
    for vInt := 0 to Retained.Count - 1 do
      Retained.Objects[vInt].Free;
  FreeAndNil(Datas);
  FreeAndNil(Sessions);
  FreeAndNil(Retained);
  inherited Destroy;
end;

function TRALMQTTJournalState.FindData(AId: Int64RAL): IntegerRAL;
var
  vLow, vHigh, vMid: IntegerRAL;
begin
  // ids grow, so the list is sorted by them
  vLow := 0;
  vHigh := Datas.Count - 1;
  while vLow <= vHigh do
  begin
    vMid := (vLow + vHigh) div 2;
    if TRALMQTTJournalData(Datas[vMid]).Id = AId then
    begin
      Result := vMid;
      Exit;
    end;
    if TRALMQTTJournalData(Datas[vMid]).Id < AId then
      vLow := vMid + 1
    else
      vHigh := vMid - 1;
  end;
  Result := -1;
end;

function TRALMQTTJournalState.Session(const AClientID: StringRAL;
  ACreate: boolean): TRALMQTTJournalSession;
var
  vIndex: IntegerRAL;
begin
  vIndex := Sessions.IndexOf(string(AClientID));
  if vIndex >= 0 then
    Result := TRALMQTTJournalSession(Sessions.Objects[vIndex])
  else if ACreate then
  begin
    Result := TRALMQTTJournalSession.Create;
    Result.ClientID := AClientID;
    Sessions.AddObject(string(AClientID), Result);
  end
  else
    Result := nil;
end;

procedure TRALMQTTJournalState.Apply(AKind: Byte; AData: PByte; ALength: IntegerRAL);
var
  vReader: TRALMQTTRecordReader;
  vSession: TRALMQTTJournalSession;
  vSub: TRALMQTTJournalSub;
  vMessage: TRALMQTTJournalMessage;
  vData: TRALMQTTJournalData;
  vIndex: IntegerRAL;
  vId: Int64RAL;
  vClientID, vText: StringRAL;
  vBytes: TRALMQTTJournalBytes;
  vPacketId: Pointer;

  /// Files AData as a message of the identifier AId (ids grow).
  procedure AddData(AId: Int64RAL; const ABytes: TBytes);
  begin
    vData := TRALMQTTJournalData.Create;
    vData.Id := AId;
    vData.Data := ABytes;
    if (Datas.Count = 0) or (TRALMQTTJournalData(Datas.Last).Id < AId) then
      Datas.Add(vData)
    else
      vData.Free; // a repeated id: the first one stays
    if AId >= NextId then
      NextId := AId + 1;
  end;

begin
  vReader.Data := AData;
  vReader.Left := ALength;
  case AKind of
    cSessionPut:
    begin
      vSession := Session(ReadString(vReader), True);
      vSession.Expiry := ReadCardinal(vReader);
      vSession.Version := ReadByte(vReader);
      // a journal '01' had no user: the session is then whoever claims it first
      vSession.HasUser := vReader.Left >= 2;
      if vSession.HasUser then
        vSession.User := ReadString(vReader)
      else
        vSession.User := '';
    end;
    cSessionDel:
    begin
      vText := ReadString(vReader);
      vIndex := Sessions.IndexOf(string(vText));
      if vIndex >= 0 then
      begin
        Sessions.Objects[vIndex].Free;
        Sessions.Delete(vIndex);
      end;
    end;
    cSubPut:
    begin
      vSession := Session(ReadString(vReader), True);
      vText := ReadString(vReader);
      vIndex := vSession.Subs.IndexOf(string(vText));
      if vIndex >= 0 then
        vSub := TRALMQTTJournalSub(vSession.Subs.Objects[vIndex])
      else
      begin
        vSub := TRALMQTTJournalSub.Create;
        vSession.Subs.AddObject(string(vText), vSub);
      end;
      vSub.Options := ReadByte(vReader);
      vSub.SubId := ReadCardinal(vReader);
    end;
    cSubDel:
    begin
      vSession := Session(ReadString(vReader), False);
      vText := ReadString(vReader);
      if vSession <> nil then
      begin
        vIndex := vSession.Subs.IndexOf(string(vText));
        if vIndex >= 0 then
        begin
          vSession.Subs.Objects[vIndex].Free;
          vSession.Subs.Delete(vIndex);
        end;
      end;
    end;
    cOutPut, cOutRef:
    begin
      vClientID := ReadString(vReader);
      vMessage := TRALMQTTJournalMessage.Create;
      try
        vMessage.Id := ReadInt64(vReader);
        if AKind = cOutRef then
          vMessage.DataId := ReadInt64(vReader);
        vMessage.QoS := ReadByte(vReader);
        vMessage.Retain := ReadByte(vReader) <> 0;
        // a journal '01' kept the bytes in the delivery: the message gets its id
        if AKind = cOutPut then
        begin
          vMessage.DataId := vMessage.Id;
          AddData(vMessage.Id, ReadRest(vReader));
        end;
      except
        vMessage.Free;
        raise;
      end;
      Session(vClientID, True).Messages.Add(vMessage);
      if vMessage.Id >= NextId then
        NextId := vMessage.Id + 1;
    end;
    cOutSent, cOutReleased, cOutDone:
    begin
      vSession := Session(ReadString(vReader), False);
      vId := ReadInt64(vReader);
      if vSession = nil then
        Exit;
      vIndex := vSession.FindMessage(vId);
      if vIndex < 0 then
        Exit;
      vMessage := TRALMQTTJournalMessage(vSession.Messages[vIndex]);
      case AKind of
        cOutSent: vMessage.PacketId := ReadWord(vReader);
        cOutReleased: vMessage.Released := True;
      else
        vMessage.Free;
        vSession.Messages.Delete(vIndex);
      end;
    end;
    cDataPut:
    begin
      vId := ReadInt64(vReader);
      AddData(vId, ReadRest(vReader));
    end;
    cInAdd, cInDel:
    begin
      vClientID := ReadString(vReader);
      vPacketId := Pointer(NativeUInt(ReadWord(vReader)));
      vSession := Session(vClientID, False);
      if vSession = nil then
        Exit;
      if AKind = cInDel then
        vSession.Incoming.Remove(vPacketId)
      else if vSession.Incoming.IndexOf(vPacketId) < 0 then
        vSession.Incoming.Add(vPacketId);
    end;
    cRetainedPut:
    begin
      vText := ReadString(vReader);
      vIndex := Retained.IndexOf(string(vText));
      if vIndex >= 0 then
        vBytes := TRALMQTTJournalBytes(Retained.Objects[vIndex])
      else
      begin
        vBytes := TRALMQTTJournalBytes.Create;
        Retained.AddObject(string(vText), vBytes);
      end;
      vBytes.Data := ReadRest(vReader);
    end;
    cRetainedDel:
    begin
      vText := ReadString(vReader);
      vIndex := Retained.IndexOf(string(vText));
      if vIndex >= 0 then
      begin
        Retained.Objects[vIndex].Free;
        Retained.Delete(vIndex);
      end;
    end;
  end;
end;

procedure TRALMQTTJournalState.Purge;
var
  vInt, vMsg, vIndex, vKeep: IntegerRAL;
  vSession: TRALMQTTJournalSession;
  vMessage: TRALMQTTJournalMessage;
begin
  { a message lives while a delivery refers to it, wherever the record of that
    delivery came: only the whole replay can tell }
  for vInt := 0 to Sessions.Count - 1 do
  begin
    vSession := TRALMQTTJournalSession(Sessions.Objects[vInt]);
    for vMsg := vSession.Messages.Count - 1 downto 0 do
    begin
      vMessage := TRALMQTTJournalMessage(vSession.Messages[vMsg]);
      vIndex := FindData(vMessage.DataId);
      if vIndex >= 0 then
        TRALMQTTJournalData(Datas[vIndex]).Live := True
      else
      begin
        // its message is gone: the delivery cannot be made
        vMessage.Free;
        vSession.Messages.Delete(vMsg);
      end;
    end;
  end;
  vKeep := 0;
  for vInt := 0 to Datas.Count - 1 do
    if TRALMQTTJournalData(Datas[vInt]).Live then
    begin
      Datas[vKeep] := Datas[vInt];
      Inc(vKeep);
    end
    else
      TObject(Datas[vInt]).Free;
  Datas.Count := vKeep;
end;

procedure TRALMQTTJournalState.WriteTo(AStream: TStream);
var
  vBuffer: TMemoryStream;
  vInt, vItem: IntegerRAL;
  vStart: Int64RAL;
  vSession: TRALMQTTJournalSession;
  vMessage: TRALMQTTJournalMessage;
  vData: TRALMQTTJournalData;

  /// What was built goes to the file once it passes cChunk.
  procedure Spill(AForce: boolean);
  begin
    if (vBuffer.Size > 0) and (AForce or (vBuffer.Size >= cChunk)) then
    begin
      AStream.WriteBuffer(vBuffer.Memory^, vBuffer.Size);
      vBuffer.Clear;
    end;
  end;

begin
  vBuffer := TMemoryStream.Create;
  try
    for vInt := 0 to Retained.Count - 1 do
    begin
      vStart := StartRecord(vBuffer, cRetainedPut);
      WriteStringTo(vBuffer, StringRAL(Retained[vInt]));
      WriteBytesTo(vBuffer, TRALMQTTJournalBytes(Retained.Objects[vInt]).Data);
      FinishRecord(vBuffer, vStart);
      Spill(False);
    end;
    // every message once, with its own identifier, before the deliveries that refer to it
    for vInt := 0 to Datas.Count - 1 do
    begin
      vData := TRALMQTTJournalData(Datas[vInt]);
      vStart := StartRecord(vBuffer, cDataPut);
      WriteInt64To(vBuffer, vData.Id);
      WriteBytesTo(vBuffer, vData.Data);
      FinishRecord(vBuffer, vStart);
      Spill(False);
    end;
    for vInt := 0 to Sessions.Count - 1 do
    begin
      vSession := TRALMQTTJournalSession(Sessions.Objects[vInt]);
      vStart := StartRecord(vBuffer, cSessionPut);
      WriteStringTo(vBuffer, vSession.ClientID);
      WriteCardinalTo(vBuffer, vSession.Expiry);
      vBuffer.WriteBuffer(vSession.Version, 1);
      if vSession.HasUser then
        WriteStringTo(vBuffer, vSession.User);
      FinishRecord(vBuffer, vStart);
      for vItem := 0 to vSession.Subs.Count - 1 do
      begin
        vStart := StartRecord(vBuffer, cSubPut);
        WriteStringTo(vBuffer, vSession.ClientID);
        WriteStringTo(vBuffer, StringRAL(vSession.Subs[vItem]));
        vBuffer.WriteBuffer(TRALMQTTJournalSub(vSession.Subs.Objects[vItem]).Options, 1);
        WriteCardinalTo(vBuffer, TRALMQTTJournalSub(vSession.Subs.Objects[vItem]).SubId);
        FinishRecord(vBuffer, vStart);
      end;
      // the same identifiers: the broker holds them
      for vItem := 0 to vSession.Messages.Count - 1 do
      begin
        vMessage := TRALMQTTJournalMessage(vSession.Messages[vItem]);
        vStart := StartRecord(vBuffer, cOutRef);
        WriteStringTo(vBuffer, vSession.ClientID);
        WriteInt64To(vBuffer, vMessage.Id);
        WriteInt64To(vBuffer, vMessage.DataId);
        vBuffer.WriteBuffer(vMessage.QoS, 1);
        vBuffer.WriteBuffer(vMessage.Retain, 1);
        FinishRecord(vBuffer, vStart);
        if vMessage.PacketId <> 0 then
        begin
          vStart := StartRecord(vBuffer, cOutSent);
          WriteStringTo(vBuffer, vSession.ClientID);
          WriteInt64To(vBuffer, vMessage.Id);
          WriteWordTo(vBuffer, vMessage.PacketId);
          FinishRecord(vBuffer, vStart);
        end;
        if vMessage.Released then
          WriteIdRecord(vBuffer, cOutReleased, vSession.ClientID, vMessage.Id);
        Spill(False);
      end;
      for vItem := 0 to vSession.Incoming.Count - 1 do
      begin
        vStart := StartRecord(vBuffer, cInAdd);
        WriteStringTo(vBuffer, vSession.ClientID);
        WriteWordTo(vBuffer, Word(NativeUInt(vSession.Incoming[vItem])));
        FinishRecord(vBuffer, vStart);
      end;
      Spill(False);
    end;
    Spill(True);
  finally
    vBuffer.Free;
  end;
end;

{ TRALMQTTJournalCompactor }

constructor TRALMQTTJournalCompactor.Create(AJournal: TRALMQTTBrokerJournal; ACut: Int64RAL);
begin
  FJournal := AJournal;
  FCut := ACut;
  inherited Create(False);
end;

destructor TRALMQTTJournalCompactor.Destroy;
begin
  FreeAndNil(FNew);
  inherited Destroy;
end;

procedure TRALMQTTJournalCompactor.Execute;
var
  vState: TRALMQTTJournalState;
  vGood, vSize: Int64RAL;
  vRound: IntegerRAL;
  vBuffer: TBytes;
  vRead: IntegerRAL;
begin
  vState := TRALMQTTJournalState.Create;
  try
    try
      // the file up to the cut, as Load would read it; written whole by Sync
      if (not FJournal.Replay(vState, cHeader, FCut, vGood, Self)) or (vGood < FCut) then
        Abort;
      vState.Purge;
      FNew := TFileStream.Create(FJournal.FFileName + cNewSuffix, fmCreate or fmShareExclusive);
      FNew.WriteBuffer(cMagic[0], SizeOf(cMagic));
      vState.WriteTo(FNew);
      FreeAndNil(vState);
      // what Sync wrote meanwhile goes after it, as it is, a few rounds
      FCopied := FCut;
      SetLength(vBuffer, cChunk);
      for vRound := 1 to 4 do
      begin
        FJournal.FFileLock.Acquire;
        try
          vSize := FJournal.FEnd;
        finally
          FJournal.FFileLock.Release;
        end;
        if vSize - FCopied < cCatchUp then
          Break;
        while (FCopied < vSize) and not Terminated do
        begin
          vRead := cChunk;
          if vSize - FCopied < vRead then
            vRead := IntegerRAL(vSize - FCopied);
          vRead := FJournal.ReadAt(FCopied, vBuffer[0], vRead);
          if vRead <= 0 then
            Abort;
          FNew.WriteBuffer(vBuffer[0], vRead);
          Inc(FCopied, vRead);
        end;
      end;
      if Terminated then
        Abort;
      RALMQTTSyncFile(FNew);
    except
      FFailed := True;
      FreeAndNil(FNew);
      DeleteFile(FJournal.FFileName + cNewSuffix);
    end;
  finally
    vState.Free;
    FJournal.FFileLock.Acquire;
    FDone := True;
    FJournal.FFileLock.Release;
  end;
end;

{ TRALMQTTBrokerJournal }

constructor TRALMQTTBrokerJournal.CreateFile(const AFileName: string; ASyncWrites: boolean);
begin
  inherited Create;
  FFileName := AFileName;
  FSyncWrites := ASyncWrites;
  FBuffer := TMemoryStream.Create;
  FPending := TMemoryStream.Create;
  FWriting := TMemoryStream.Create;
  FFileLock := TCriticalSection.Create;
  FPendLock := TCriticalSection.Create;
  FSyncLock := TCriticalSection.Create;
  FNextId := 1;
  ForceDirectories(ExtractFilePath(AFileName));
  // a compaction that stopped between deleting and renaming (before the swap was one step)
  if (not FileExists(AFileName)) and FileExists(AFileName + cNewSuffix) then
    RenameFile(AFileName + cNewSuffix, AFileName);
  OpenFile;
  Load;
end;

destructor TRALMQTTBrokerJournal.Destroy;
begin
  FClosing := True;
  if FCompactor <> nil then
  begin
    // a compaction running is let go: the journal stays as it is
    FCompactor.Terminate;
    FCompactor.WaitFor;
    FreeAndNil(FCompactor);
    DeleteFile(FFileName + cNewSuffix);
  end;
  if FStream <> nil then
    try
      // everything recorded, also what no acknowledgement waited for
      Flush;
      SyncAll;
    except
      // what could not be written is lost with the broker that stops
    end;
  FreeAndNil(FStream);
  FreeAndNil(FBuffer);
  FreeAndNil(FPending);
  FreeAndNil(FWriting);
  FreeAndNil(FState);
  FreeAndNil(FSyncLock);
  FreeAndNil(FPendLock);
  FreeAndNil(FFileLock);
  inherited Destroy;
end;

procedure TRALMQTTBrokerJournal.OpenFile;
begin
  try
    if FileExists(FFileName) then
      FStream := TFileStream.Create(FFileName, fmOpenReadWrite or fmShareExclusive)
    else
      FStream := TFileStream.Create(FFileName, fmCreate or fmShareExclusive);
  except
    on e: Exception do
      raise ERALMQTTError.CreateReason(MQTTRC_ImplementationError,
        Format(emMQTTStoreLocked, [FFileName, e.Message]));
  end;
  FEnd := FStream.Size;
end;

function TRALMQTTBrokerJournal.ReadAt(APosition: Int64RAL; var ABuffer;
  ACount: IntegerRAL): IntegerRAL;
begin
  FFileLock.Acquire;
  try
    FStream.Position := APosition;
    Result := FStream.Read(ABuffer, ACount);
  finally
    FFileLock.Release;
  end;
end;

function TRALMQTTBrokerJournal.Replay(AState: TRALMQTTJournalState; AFrom, ATo: Int64RAL;
  out AGood: Int64RAL; AThread: TThread): boolean;
var
  vBuffer: TBytes;
  vBase: Int64RAL;
  vHave, vOffset, vRead, vWant: IntegerRAL;
  vLen, vCRC: Cardinal;

  { at least ANeed bytes from vOffset in vBuffer; False at the end of the range }
  function Need(ANeed: IntegerRAL): boolean;
  begin
    if vOffset > 0 then
    begin
      // what was read and not parsed goes to the front
      if vHave > vOffset then
        Move(vBuffer[vOffset], vBuffer[0], vHave - vOffset);
      Inc(vBase, vOffset);
      Dec(vHave, vOffset);
      vOffset := 0;
    end;
    if ANeed > Length(vBuffer) then
      SetLength(vBuffer, ANeed);
    while vHave < ANeed do
    begin
      vWant := Length(vBuffer) - vHave;
      if vBase + vHave + vWant > ATo then
        vWant := IntegerRAL(ATo - vBase - vHave);
      if vWant <= 0 then
        Break;
      vRead := ReadAt(vBase + vHave, vBuffer[vHave], vWant);
      if vRead <= 0 then
        Break;
      Inc(vHave, vRead);
    end;
    Result := vHave >= ANeed;
  end;

begin
  Result := True;
  AGood := AFrom;
  SetLength(vBuffer, cChunk);
  vBase := AFrom;
  vHave := 0;
  vOffset := 0;
  while Need(8) do
  begin
    if (AThread <> nil) and TRALMQTTJournalCompactor(AThread).Terminated then
    begin
      Result := False;
      Exit;
    end;
    vLen := (Cardinal(vBuffer[vOffset]) shl 24) or (Cardinal(vBuffer[vOffset + 1]) shl 16) or
            (Cardinal(vBuffer[vOffset + 2]) shl 8) or vBuffer[vOffset + 3];
    vCRC := (Cardinal(vBuffer[vOffset + 4]) shl 24) or (Cardinal(vBuffer[vOffset + 5]) shl 16) or
            (Cardinal(vBuffer[vOffset + 6]) shl 8) or vBuffer[vOffset + 7];
    // a length beyond what is left is a record cut short
    if (vLen = 0) or (vLen > cMaxRecord) or (vBase + vOffset + 8 + vLen > ATo) then
      Break;
    if not Need(8 + IntegerRAL(vLen)) then
      Break;
    if RALMQTTCRC32(@vBuffer[vOffset + 8], vLen) <> vCRC then
      Break;
    try
      AState.Apply(vBuffer[vOffset + 8], @vBuffer[vOffset + 9], vLen - 1);
    except
      // a record that does not read is skipped; the CRC said it was written whole
    end;
    Inc(vOffset, 8 + IntegerRAL(vLen));
    AGood := vBase + vOffset;
  end;
end;

procedure TRALMQTTBrokerJournal.Load;
var
  vHeader: array[0..7] of AnsiChar;
  vGood: Int64RAL;
begin
  FState := TRALMQTTJournalState.Create;
  if FStream.Size < cHeader then
  begin
    FStream.Size := 0;
    FStream.WriteBuffer(cMagic[0], SizeOf(cMagic));
    FEnd := cHeader;
    FCompactAt := cCompactAbove;
    Exit;
  end;
  FStream.Position := 0;
  FStream.ReadBuffer(vHeader[0], SizeOf(vHeader));
  // '01' is read as well: its records are a subset of these
  if not CompareMem(@vHeader[0], @cMagic[0], 6) or (vHeader[6] <> '0') or
     not (vHeader[7] in ['1', '2']) then
    raise ERALMQTTError.CreateReason(MQTTRC_ImplementationError,
      Format(emMQTTStoreInvalid, [FFileName]));
  Replay(FState, cHeader, FStream.Size, vGood, nil);
  // a record cut by a crash goes; the rest stays
  if vGood < FStream.Size then
    FStream.Size := vGood;
  FState.Purge;
  FNextId := FState.NextId;
  // written again, compacted, in this version's format: the broker is not serving yet
  WriteCompacted(FState);
  FCompactAt := FStream.Size * 4;
  if FCompactAt < cCompactAbove then
    FCompactAt := cCompactAbove;
end;

function TRALMQTTBrokerJournal.WriteCompacted(AState: TRALMQTTJournalState): boolean;
var
  vNew: TFileStream;
  vTemp: string;
begin
  Result := False;
  vTemp := FFileName + cNewSuffix;
  try
    vNew := TFileStream.Create(vTemp, fmCreate or fmShareExclusive);
    try
      vNew.WriteBuffer(cMagic[0], SizeOf(cMagic));
      AState.WriteTo(vNew);
      RALMQTTSyncFile(vNew);
    finally
      vNew.Free;
    end;
  except
    DeleteFile(vTemp);
    Exit;
  end;
  FreeAndNil(FStream);
  try
    Result := RALMQTTReplaceFile(vTemp, FFileName);
    if not Result then
      DeleteFile(vTemp);
  finally
    OpenFile;
  end;
end;

procedure TRALMQTTBrokerJournal.CompactStep;
var
  vCompactor: TRALMQTTJournalCompactor;
  vBuffer: TBytes;
  vRead: IntegerRAL;
  vSwapped: boolean;
  vNewSize: Int64RAL;
begin
  // under FSyncLock and FFileLock, with FStream open
  vCompactor := TRALMQTTJournalCompactor(FCompactor);
  if vCompactor = nil then
  begin
    if (not FClosing) and (FEnd > FCompactAt) then
      FCompactor := TRALMQTTJournalCompactor.Create(Self, FEnd);
    Exit;
  end;
  if not vCompactor.FDone then
    Exit;
  vSwapped := False;
  vNewSize := 0;
  try
    try
      if not vCompactor.FFailed then
      begin
        // what was written since its last round, then the swap in one step
        SetLength(vBuffer, cChunk);
        while vCompactor.FCopied < FEnd do
        begin
          FStream.Position := vCompactor.FCopied;
          vRead := cChunk;
          if FEnd - vCompactor.FCopied < vRead then
            vRead := IntegerRAL(FEnd - vCompactor.FCopied);
          vRead := FStream.Read(vBuffer[0], vRead);
          if vRead <= 0 then
            Abort;
          vCompactor.FNew.WriteBuffer(vBuffer[0], vRead);
          Inc(vCompactor.FCopied, vRead);
        end;
        // the new file holds every write, on the disk already
        RALMQTTSyncFile(vCompactor.FNew);
        vNewSize := vCompactor.FNew.Size;
        FreeAndNil(vCompactor.FNew);
        FreeAndNil(FStream);
        vSwapped := RALMQTTReplaceFile(FFileName + cNewSuffix, FFileName);
        OpenFile;
      end;
    except
      { what was written stays where it is: the journal goes on in the file it
        has, and one that did not open again is opened by the next Sync, which
        raises if it still cannot }
    end;
  finally
    vCompactor.WaitFor;
    FreeAndNil(FCompactor);
    if not vSwapped then
      DeleteFile(FFileName + cNewSuffix);
    // the next one when the file is four times what this one left (twice, after a failure)
    if vSwapped then
      FCompactAt := vNewSize * 4
    else
      FCompactAt := FEnd * 2;
    if FCompactAt < cCompactAbove then
      FCompactAt := cCompactAbove;
  end;
end;

function TRALMQTTBrokerJournal.Flush: Int64RAL;
begin
  Result := 0;
  if FBuffer.Size = 0 then
    Exit;
  FPendLock.Acquire;
  try
    FPending.WriteBuffer(FBuffer.Memory^, FBuffer.Size);
    Inc(FSealed);
    Result := FSealed;
  finally
    FPendLock.Release;
  end;
  FBuffer.Clear;
end;

procedure TRALMQTTBrokerJournal.Sync(ATicket: Int64RAL);
var
  vTarget: Int64RAL;
  vSwap: TMemoryStream;
begin
  if ATicket <= 0 then
    Exit;
  FSyncLock.Acquire;
  try
    // a Sync that began after this ticket was sealed wrote it: nothing to do
    if FSynced >= ATicket then
      Exit;
    { everything sealed until now goes in this write: the threads waiting
      behind find their tickets written (group commit) }
    FPendLock.Acquire;
    vSwap := FPending;
    FPending := FWriting;
    FWriting := vSwap;
    vTarget := FSealed;
    FPendLock.Release;
    FFileLock.Acquire;
    try
      try
        // a reopening that failed (a swap) is tried again
        if FStream = nil then
          OpenFile;
        if FWriting.Size > 0 then
        begin
          // at the end of the last whole record: over what a failed write left
          FStream.Position := FEnd;
          FStream.WriteBuffer(FWriting.Memory^, FWriting.Size);
          if FSyncWrites then
            RALMQTTSyncFile(FStream);
          Inc(FEnd, FWriting.Size);
        end;
      except
        { the records wait for the next Sync, before what was sealed meanwhile:
          that write goes over this one, at least as long }
        FPendLock.Acquire;
        FWriting.Seek(0, soEnd);
        FWriting.WriteBuffer(FPending.Memory^, FPending.Size);
        vSwap := FPending;
        FPending := FWriting;
        FWriting := vSwap;
        FPendLock.Release;
        FWriting.Clear;
        raise;
      end;
      FWriting.Clear;
      FSynced := vTarget;
      CompactStep;
    finally
      FFileLock.Release;
    end;
  finally
    FSyncLock.Release;
  end;
end;

procedure TRALMQTTBrokerJournal.SyncAll;
begin
  Sync(High(Int64RAL));
end;

function TRALMQTTBrokerJournal.TakeState: TRALMQTTJournalState;
begin
  Result := FState;
  FState := nil;
end;

{ ---- the records ---- }

function TRALMQTTBrokerJournal.Start(AKind: Byte): Int64RAL;
begin
  Result := StartRecord(FBuffer, AKind);
end;

procedure TRALMQTTBrokerJournal.Finish(AStart: Int64RAL);
begin
  FinishRecord(FBuffer, AStart);
end;

procedure TRALMQTTBrokerJournal.PutRaw(AData: Pointer; ALength: IntegerRAL);
begin
  if ALength > 0 then
    FBuffer.WriteBuffer(AData^, ALength);
end;

procedure TRALMQTTBrokerJournal.PutString(const AValue: StringRAL);
begin
  WriteStringTo(FBuffer, AValue);
end;

procedure TRALMQTTBrokerJournal.PutWord(AValue: Word);
begin
  WriteWordTo(FBuffer, AValue);
end;

procedure TRALMQTTBrokerJournal.PutCardinal(AValue: Cardinal);
begin
  WriteCardinalTo(FBuffer, AValue);
end;

procedure TRALMQTTBrokerJournal.PutInt64(AValue: Int64RAL);
begin
  WriteInt64To(FBuffer, AValue);
end;

procedure TRALMQTTBrokerJournal.SessionPut(const AClientID: StringRAL; AExpiry: Cardinal;
  AVersion: TRALMQTTVersion; const AUser: StringRAL);
var
  vStart: Int64RAL;
  vVersion: Byte;
begin
  vStart := Start(cSessionPut);
  PutString(AClientID);
  PutCardinal(AExpiry);
  vVersion := Ord(AVersion);
  PutRaw(@vVersion, 1);
  // the user: after a restart the session is still its user's, and nobody else's
  PutString(AUser);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.SessionDel(const AClientID: StringRAL);
var
  vStart: Int64RAL;
begin
  vStart := Start(cSessionDel);
  PutString(AClientID);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.SubPut(const AClientID, AFilter: StringRAL; AOptions: Byte;
  ASubId: Cardinal);
var
  vStart: Int64RAL;
begin
  vStart := Start(cSubPut);
  PutString(AClientID);
  PutString(AFilter);
  PutRaw(@AOptions, 1);
  PutCardinal(ASubId);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.SubDel(const AClientID, AFilter: StringRAL);
var
  vStart: Int64RAL;
begin
  vStart := Start(cSubDel);
  PutString(AClientID);
  PutString(AFilter);
  Finish(vStart);
end;

function TRALMQTTBrokerJournal.DataPut(const AData: TBytes): Int64RAL;
var
  vStart: Int64RAL;
begin
  Result := FNextId;
  Inc(FNextId);
  vStart := Start(cDataPut);
  PutInt64(Result);
  PutRaw(Pointer(AData), Length(AData));
  Finish(vStart);
end;

function TRALMQTTBrokerJournal.OutPut(const AClientID: StringRAL; ADataId: Int64RAL;
  AQoS: Byte; ARetain: boolean): Int64RAL;
var
  vStart: Int64RAL;
  vFlag: Byte;
begin
  Result := FNextId;
  Inc(FNextId);
  vStart := Start(cOutRef);
  PutString(AClientID);
  PutInt64(Result);
  PutInt64(ADataId);
  PutRaw(@AQoS, 1);
  vFlag := Ord(ARetain);
  PutRaw(@vFlag, 1);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.OutSent(const AClientID: StringRAL; AId: Int64RAL;
  APacketId: Word);
var
  vStart: Int64RAL;
begin
  if AId = 0 then
    Exit;
  vStart := Start(cOutSent);
  PutString(AClientID);
  PutInt64(AId);
  PutWord(APacketId);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.OutReleased(const AClientID: StringRAL; AId: Int64RAL);
begin
  if AId <> 0 then
    WriteIdRecord(FBuffer, cOutReleased, AClientID, AId);
end;

procedure TRALMQTTBrokerJournal.OutDone(const AClientID: StringRAL; AId: Int64RAL);
begin
  if AId <> 0 then
    WriteIdRecord(FBuffer, cOutDone, AClientID, AId);
end;

procedure TRALMQTTBrokerJournal.InAdd(const AClientID: StringRAL; APacketId: Word);
var
  vStart: Int64RAL;
begin
  vStart := Start(cInAdd);
  PutString(AClientID);
  PutWord(APacketId);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.InDel(const AClientID: StringRAL; APacketId: Word);
var
  vStart: Int64RAL;
begin
  vStart := Start(cInDel);
  PutString(AClientID);
  PutWord(APacketId);
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.RetainedPut(const ATopic: StringRAL; const AData: TBytes);
var
  vStart: Int64RAL;
begin
  vStart := Start(cRetainedPut);
  PutString(ATopic);
  PutRaw(Pointer(AData), Length(AData));
  Finish(vStart);
end;

procedure TRALMQTTBrokerJournal.RetainedDel(const ATopic: StringRAL);
var
  vStart: Int64RAL;
begin
  vStart := Start(cRetainedDel);
  PutString(ATopic);
  Finish(vStart);
end;

end.
