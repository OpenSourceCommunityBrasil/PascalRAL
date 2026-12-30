{ The store of the chat bot: keys and values with a time to live, in memory, with an
  optional journal file that reaches the disk before each change returns. }
unit RALChatStore;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  {$IFNDEF FPC}
    {$IFDEF RALWindows}
    Windows,
    {$ENDIF}
    {$IFDEF POSIX}
    Posix.Unistd,
    {$ENDIF}
  {$ENDIF}
  Classes, SysUtils, SyncObjs, DateUtils,
  RALTypes, RALConsts, RALTools, RALKeyValueStore, RALChatMessage;

type
  { A memory store (every operation atomic under one lock; keys compared exactly, case
    included) that can keep a journal:
    set PersistFile and what was stored comes back after a restart, with the time to
    live that was left. A change is written under the lock into a buffer and reaches
    the disk outside it, one write and one flush for every thread waiting (group
    commit), before the change returns; reads never wait for the disk. }
  TRALChatStore = class(TRALKeyValueStore)
  private
    FCompactEvery: Integer;
    /// Whether the writes since the last compaction call for one; under FLock.
    FCompactDue: Boolean;
    /// The end of the last whole write in the journal; under FSyncLock.
    FEnd: Int64RAL;
    /// The keys and their entries, sorted.
    FEntries: TStringList;
    /// The open journal file, nil without PersistFile; under FSyncLock.
    FJournal: TFileStream;
    /// Whether changes are journaled (PersistFile set and open); under FLock.
    FJournaling: Boolean;
    /// Guards the entries and the records sealed.
    FLock: TCriticalSection;
    /// The records sealed and not written yet; under FLock.
    FPending: TMemoryStream;
    FPersistFile: string;
    /// The number of the last record sealed; under FLock.
    FSealed: Int64RAL;
    /// The number of the last record on the disk; under FSyncLock.
    FSynced: Int64RAL;
    { Held by whoever writes the journal (Sync, a compaction, opening and closing it),
      taken before FLock. }
    FSyncLock: TCriticalSection;
    FWallClock: TRALStoreClock;
    /// The records a Sync is writing; under FSyncLock.
    FWriting: TMemoryStream;
    /// Writes since the last compaction.
    FWrites: Integer;

    { Seals a line of the journal (under FLock): its number for Sync, 0 when nothing
      is journaled. }
    function Append(const ALine: string): Int64RAL;
    /// Writes what is sealed and closes the journal.
    procedure CloseJournal;
    { Rewrites the journal with the live entries only; under FSyncLock, outside
      FLock. }
    procedure Compact;
    /// The entry of AKey, nil when missing or expired (which removes it).
    function Live(const AKey: StringRAL; ANow: Int64RAL): TRALStoreEntry;
    /// Seals a Put of AKey (under FLock); its number for Sync.
    function LogPut(const AKey: StringRAL; const AValue: RawByteString; ATTL: Int64RAL): Int64RAL;
    /// Opens the journal: reads it, compacts it and keeps it open for writing.
    procedure OpenJournal;
    /// Opens the journal file again after a swap that failed; under FSyncLock.
    procedure ReopenJournal;
    /// Applies one line of the journal.
    procedure Replay(const ALine: string);
    procedure SetPersistFile(const AValue: string);
    /// Stores a value without journaling it.
    procedure Store(const AKey: StringRAL; const AValue: RawByteString; ATTL: Int64RAL;
      ANow: Int64RAL);
    /// Removes expired entries.
    procedure Sweep(ANow: Int64RAL);
    { Returns once the record ATicket is on the disk (outside FLock): writes, with one
      flush, everything sealed until now, and compacts when it is due. }
    procedure Sync(ATicket: Int64RAL);
    /// The time of day, Unix milliseconds (WallClock when set).
    function WallNow: Int64RAL;
    /// Counts a write (under FLock) and tells when a compaction is due.
    procedure Wrote;
  protected
    procedure Loaded; override;
    function NowMs: Int64RAL; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure Clear; override;
    /// Number of keys kept, expired ones not yet swept included.
    function Count: IntegerRAL;
    function Delete(const AKey: StringRAL): boolean; override;
    function Expire(const AKey: StringRAL; ATTL: Int64RAL): boolean; override;
    function Get(const AKey: StringRAL; out AValue: RawByteString): boolean; override;
    function Increment(const AKey: StringRAL; ADelta: Int64RAL;
      ATTL: Int64RAL = 0): Int64RAL; override;
    procedure Put(const AKey: StringRAL; const AValue: RawByteString;
      ATTL: Int64RAL = 0); override;
    function TimeToLive(const AKey: StringRAL): Int64RAL; override;

    /// The time of day the journal uses, in Unix milliseconds; a test sets one.
    property WallClock: TRALStoreClock read FWallClock write FWallClock;
  published
    { Writes to the journal before it is compacted, and at least as many as the keys
      kept, so that a compaction costs a constant share of each write. }
    property CompactEvery: Integer read FCompactEvery write FCompactEvery default 2000;
    { The journal file; empty keeps everything in memory only. Setting it reads
      the file and then keeps it. }
    property PersistFile: string read FPersistFile write SetPersistFile;
  end;

implementation

const
  /// The hexadecimal digits.
  cHex = '0123456789abcdef';

/// The bytes of AValue in lowercase hexadecimal.
function ToHex(const AValue: RawByteString): string;
var
  vIdx: Integer;
begin
  Result := '';
  SetLength(Result, Length(AValue) * 2);
  for vIdx := 1 to Length(AValue) do
  begin
    Result[vIdx * 2 - 1] := cHex[(Ord(AValue[vIdx]) shr 4) + 1];
    Result[vIdx * 2] := cHex[(Ord(AValue[vIdx]) and 15) + 1];
  end;
end;

/// Reads the hexadecimal AText back into bytes; False when it is not valid.
function FromHex(const AText: string; out AValue: RawByteString): Boolean;
var
  vIdx, vHi, vLo: Integer;

  function Nibble(AChar: Char): Integer;
  begin
    case AChar of
      '0'..'9': Result := Ord(AChar) - 48;
      'a'..'f': Result := Ord(AChar) - 87;
    else
      Result := -1;
    end;
  end;

begin
  Result := False;
  AValue := '';
  if Odd(Length(AText)) then
    Exit;
  SetLength(AValue, Length(AText) div 2);
  for vIdx := 1 to Length(AValue) do
  begin
    vHi := Nibble(AText[vIdx * 2 - 1]);
    vLo := Nibble(AText[vIdx * 2]);
    if (vHi < 0) or (vLo < 0) then
      Exit;
    AValue[vIdx] := AnsiChar(vHi * 16 + vLo);
  end;
  Result := True;
end;

/// Flushes AStream to the disk (fsync, FlushFileBuffers).
procedure SyncFile(AStream: TFileStream);
begin
  {$IFDEF FPC}
  FileFlush(AStream.Handle);
  {$ELSE}
    {$IFDEF RALWindows}
    FlushFileBuffers(AStream.Handle);
    {$ELSE}
    fsync(AStream.Handle);
    {$ENDIF}
  {$ENDIF}
end;

/// Appends the bytes of AStream from AFrom to its end onto ATarget.
procedure AppendRest(ATarget, AStream: TMemoryStream; AFrom: NativeInt);
begin
  if AStream.Size > AFrom then
    ATarget.WriteBuffer((PAnsiChar(AStream.Memory) + AFrom)^, AStream.Size - AFrom);
end;

{ TRALChatStore }

constructor TRALChatStore.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCompactEvery := 2000;
  // the keys carry the platforms' ids, which differ by case: compared exactly
  FEntries := TRALChatKeyList.Create;
  FEntries.Sorted := True;
  FEntries.Duplicates := dupError;
  FLock := TCriticalSection.Create;
  FSyncLock := TCriticalSection.Create;
  FPending := TMemoryStream.Create;
  FWriting := TMemoryStream.Create;
end;

destructor TRALChatStore.Destroy;
var
  vIdx: Integer;
begin
  CloseJournal;
  for vIdx := 0 to FEntries.Count - 1 do
    FEntries.Objects[vIdx].Free;
  FEntries.Free;
  FWriting.Free;
  FPending.Free;
  FSyncLock.Free;
  FLock.Free;
  inherited Destroy;
end;

function TRALChatStore.Append(const ALine: string): Int64RAL;
var
  vText: UTF8String;
begin
  Result := 0;
  if not FJournaling then
    Exit;
  vText := UTF8String(ALine + #10);
  FPending.WriteBuffer(vText[1], Length(vText));
  Inc(FSealed);
  Result := FSealed;
end;

procedure TRALChatStore.Clear;
var
  vIdx: Integer;
  vTicket: Int64RAL;
begin
  FLock.Enter;
  try
    for vIdx := 0 to FEntries.Count - 1 do
      FEntries.Objects[vIdx].Free;
    FEntries.Clear;
    vTicket := Append('C');
    Wrote;
  finally
    FLock.Leave;
  end;
  Sync(vTicket);
end;

procedure TRALChatStore.CloseJournal;
begin
  try
    // a change whose own Sync failed still goes to the disk
    Sync(High(Int64RAL));
  except
    // closing goes on: what could not be written is lost with the store
  end;
  FSyncLock.Enter;
  try
    FLock.Enter;
    try
      FJournaling := False;
      FPending.Clear;
    finally
      FLock.Leave;
    end;
    FWriting.Clear;
    FreeAndNil(FJournal);
  finally
    FSyncLock.Leave;
  end;
end;

procedure TRALChatStore.Compact;
var
  vKeys: array of string;
  vValues: array of RawByteString;
  vTTLs: array of Int64RAL;
  vIdx, vCount: Integer;
  vEntry: TRALStoreEntry;
  vNow, vWall, vCut, vCutSize: Int64RAL;
  vTmp: TFileStream;
  vText: UTF8String;
  vRest: TMemoryStream;
begin
  if FPersistFile = '' then
    Exit;
  // under the lock only the snapshot: references to the keys and values
  FLock.Enter;
  try
    vNow := Current;
    Sweep(vNow);
    vWall := WallNow;
    vCount := FEntries.Count;
    SetLength(vKeys, vCount);
    SetLength(vValues, vCount);
    SetLength(vTTLs, vCount);
    for vIdx := 0 to vCount - 1 do
    begin
      vEntry := TRALStoreEntry(FEntries.Objects[vIdx]);
      vKeys[vIdx] := FEntries[vIdx];
      vValues[vIdx] := vEntry.Value;
      if vEntry.Expires = 0 then
        vTTLs[vIdx] := 0
      else
        vTTLs[vIdx] := vEntry.Expires - vNow;
    end;
    // what is sealed until now is in the snapshot
    vCut := FSealed;
    vCutSize := FPending.Size;
    FCompactDue := False;
    FWrites := 0;
  finally
    FLock.Leave;
  end;
  vTmp := TFileStream.Create(FPersistFile + '.tmp', fmCreate);
  try
    for vIdx := 0 to vCount - 1 do
    begin
      vText := UTF8String(Format('P %d %d %s %s'#10, [vWall, vTTLs[vIdx],
        ToHex(RawByteString(UTF8String(vKeys[vIdx]))), ToHex(vValues[vIdx])]));
      vTmp.WriteBuffer(vText[1], Length(vText));
    end;
    SyncFile(vTmp);
  finally
    vTmp.Free;
  end;
  FreeAndNil(FJournal);
  if FileExists(FPersistFile) then
    DeleteFile(FPersistFile);
  // a journal missing now is opened again by the next Sync (ReopenJournal)
  if not RenameFile(FPersistFile + '.tmp', FPersistFile) then
    raise ERALChatError.CreateFmt(emChatJournalWrite, [ExtractFileName(FPersistFile)]);
  FJournal := TFileStream.Create(FPersistFile, fmOpenReadWrite or fmShareDenyWrite);
  FEnd := FJournal.Size;
  // the records the snapshot holds leave the buffer; the later ones stay
  FLock.Enter;
  try
    vRest := TMemoryStream.Create;
    try
      AppendRest(vRest, FPending, NativeInt(vCutSize));
      FPending.Clear;
      AppendRest(FPending, vRest, 0);
    finally
      vRest.Free;
    end;
  finally
    FLock.Leave;
  end;
  if vCut > FSynced then
    FSynced := vCut;
end;

function TRALChatStore.Count: IntegerRAL;
begin
  FLock.Enter;
  try
    Result := FEntries.Count;
  finally
    FLock.Leave;
  end;
end;

function TRALChatStore.Delete(const AKey: StringRAL): boolean;
var
  vIdx: Integer;
  vTicket: Int64RAL;
begin
  vTicket := 0;
  FLock.Enter;
  try
    Result := Live(AKey, Current) <> nil;
    if Result then
    begin
      vIdx := FEntries.IndexOf(string(AKey));
      FEntries.Objects[vIdx].Free;
      FEntries.Delete(vIdx);
      vTicket := Append('D ' + ToHex(RawByteString(AKey)));
      Wrote;
    end;
  finally
    FLock.Leave;
  end;
  Sync(vTicket);
end;

function TRALChatStore.Expire(const AKey: StringRAL; ATTL: Int64RAL): boolean;
var
  vEntry: TRALStoreEntry;
  vNow, vTicket: Int64RAL;
begin
  vTicket := 0;
  FLock.Enter;
  try
    vNow := Current;
    vEntry := Live(AKey, vNow);
    Result := vEntry <> nil;
    if Result then
    begin
      if ATTL > 0 then
        vEntry.Expires := vNow + ATTL
      else
      begin
        vEntry.Expires := 0;
        ATTL := 0;
      end;
      // the time to live only: a session renewed on each message keeps its value
      if FJournaling then
        vTicket := Append(Format('E %d %d %s', [WallNow, ATTL, ToHex(RawByteString(AKey))]));
      Wrote;
    end;
  finally
    FLock.Leave;
  end;
  Sync(vTicket);
end;

function TRALChatStore.Get(const AKey: StringRAL; out AValue: RawByteString): boolean;
var
  vEntry: TRALStoreEntry;
begin
  FLock.Enter;
  try
    vEntry := Live(AKey, Current);
    Result := vEntry <> nil;
    if Result then
      AValue := vEntry.Value
    else
      AValue := '';
  finally
    FLock.Leave;
  end;
end;

function TRALChatStore.Increment(const AKey: StringRAL; ADelta: Int64RAL;
  ATTL: Int64RAL): Int64RAL;
var
  vEntry: TRALStoreEntry;
  vNow, vLeft, vTicket: Int64RAL;
begin
  FLock.Enter;
  try
    vNow := Current;
    vEntry := Live(AKey, vNow);
    if vEntry = nil then
    begin
      Result := ADelta;
      Store(AKey, RawByteString(IntToStr(Result)), ATTL, vNow);
      vTicket := LogPut(AKey, RawByteString(IntToStr(Result)), ATTL);
    end
    else
    begin
      Result := StrToInt64Def(string(vEntry.Value), 0) + ADelta;
      vEntry.Value := RawByteString(IntToStr(Result));
      if vEntry.Expires = 0 then
        vLeft := 0
      else
        vLeft := vEntry.Expires - vNow;
      vTicket := LogPut(AKey, vEntry.Value, vLeft);
    end;
    Wrote;
  finally
    FLock.Leave;
  end;
  Sync(vTicket);
end;

function TRALChatStore.Live(const AKey: StringRAL; ANow: Int64RAL): TRALStoreEntry;
var
  vIdx: Integer;
begin
  Result := nil;
  vIdx := FEntries.IndexOf(string(AKey));
  if vIdx < 0 then
    Exit;
  Result := TRALStoreEntry(FEntries.Objects[vIdx]);
  if (Result.Expires <> 0) and (Result.Expires <= ANow) then
  begin
    Result.Free;
    FEntries.Delete(vIdx);
    Result := nil;
  end;
end;

procedure TRALChatStore.Loaded;
begin
  inherited Loaded;
  if (FPersistFile <> '') and not (csDesigning in ComponentState) then
    OpenJournal;
end;

function TRALChatStore.LogPut(const AKey: StringRAL; const AValue: RawByteString;
  ATTL: Int64RAL): Int64RAL;
begin
  Result := 0;
  if not FJournaling then
    Exit;
  if ATTL < 0 then
    ATTL := 0;
  Result := Append(Format('P %d %d %s %s', [WallNow, ATTL, ToHex(RawByteString(AKey)),
    ToHex(AValue)]));
end;

function TRALChatStore.NowMs: Int64RAL;
begin
  Result := RALTickMicro div 1000;
end;

procedure TRALChatStore.OpenJournal;
var
  vLines: TStringList;
  vIdx: Integer;
  vFile: string;
begin
  CloseJournal;
  FSyncLock.Enter;
  try
    FLock.Enter;
    try
      for vIdx := 0 to FEntries.Count - 1 do
        FEntries.Objects[vIdx].Free;
      FEntries.Clear;
      vFile := FPersistFile;
      // a crash between deleting the old journal and renaming the new one leaves the .tmp
      if not FileExists(vFile) and FileExists(vFile + '.tmp') then
        RenameFile(vFile + '.tmp', vFile);
      if FileExists(vFile) then
      begin
        vLines := TStringList.Create;
        try
          vLines.LoadFromFile(vFile);
          for vIdx := 0 to vLines.Count - 1 do
            Replay(vLines[vIdx]);
        finally
          vLines.Free;
        end;
      end;
      FJournaling := True;
    finally
      FLock.Leave;
    end;
    Compact;
  finally
    FSyncLock.Leave;
  end;
end;

procedure TRALChatStore.Put(const AKey: StringRAL; const AValue: RawByteString;
  ATTL: Int64RAL);
var
  vTicket: Int64RAL;
begin
  FLock.Enter;
  try
    Store(AKey, AValue, ATTL, Current);
    vTicket := LogPut(AKey, AValue, ATTL);
    Wrote;
  finally
    FLock.Leave;
  end;
  Sync(vTicket);
end;

procedure TRALChatStore.ReopenJournal;
var
  vFile: string;
begin
  vFile := FPersistFile;
  // a compaction that failed left its snapshot in the .tmp: never an empty journal
  if not FileExists(vFile) and FileExists(vFile + '.tmp') and
     not RenameFile(vFile + '.tmp', vFile) then
    raise ERALChatError.CreateFmt(emChatJournalWrite, [ExtractFileName(vFile)]);
  if not FileExists(vFile) then
    TFileStream.Create(vFile, fmCreate).Free;
  FJournal := TFileStream.Create(vFile, fmOpenReadWrite or fmShareDenyWrite);
  FEnd := FJournal.Size;
end;

procedure TRALChatStore.Replay(const ALine: string);
var
  vParts: TStringList;
  vKey, vValue: RawByteString;
  vWrote, vTTL, vLeft, vWall: Int64RAL;
  vIdx: Integer;
begin
  if ALine = '' then
    Exit;
  vParts := TStringList.Create;
  try
    vParts.Delimiter := ' ';
    vParts.StrictDelimiter := True;
    vParts.DelimitedText := ALine;
    if vParts[0] = 'C' then
    begin
      for vIdx := 0 to FEntries.Count - 1 do
        FEntries.Objects[vIdx].Free;
      FEntries.Clear;
    end
    else if (vParts[0] = 'D') and (vParts.Count = 2) then
    begin
      if FromHex(vParts[1], vKey) then
      begin
        vIdx := FEntries.IndexOf(string(UTF8String(vKey)));
        if vIdx >= 0 then
        begin
          FEntries.Objects[vIdx].Free;
          FEntries.Delete(vIdx);
        end;
      end;
    end
    else if (vParts[0] = 'E') and (vParts.Count = 4) then
    begin
      // a new time to live for a key that is there
      if FromHex(vParts[3], vKey) then
      begin
        vIdx := FEntries.IndexOf(string(UTF8String(vKey)));
        if vIdx >= 0 then
        begin
          vWrote := StrToInt64Def(vParts[1], 0);
          vTTL := StrToInt64Def(vParts[2], 0);
          vLeft := vTTL - (WallNow - vWrote);
          if vTTL <= 0 then
            TRALStoreEntry(FEntries.Objects[vIdx]).Expires := 0
          else if vLeft > 0 then
            TRALStoreEntry(FEntries.Objects[vIdx]).Expires := Current + vLeft
          else
          begin
            FEntries.Objects[vIdx].Free;
            FEntries.Delete(vIdx);
          end;
        end;
      end;
    end
    else if (vParts[0] = 'P') and (vParts.Count = 5) then
    begin
      // a line cut by a power failure fails the hex test and is dropped
      if FromHex(vParts[3], vKey) and FromHex(vParts[4], vValue) then
      begin
        vWrote := StrToInt64Def(vParts[1], 0);
        vTTL := StrToInt64Def(vParts[2], 0);
        vWall := WallNow;
        if vTTL <= 0 then
          Store(StringRAL(vKey), vValue, 0, Current)
        else
        begin
          vLeft := vTTL - (vWall - vWrote);
          if vLeft > 0 then
            Store(StringRAL(vKey), vValue, vLeft, Current)
          else
          begin
            // gone by now unless a later E renews it: kept as expired until the sweep
            Store(StringRAL(vKey), vValue, 0, Current);
            vIdx := FEntries.IndexOf(string(UTF8String(vKey)));
            TRALStoreEntry(FEntries.Objects[vIdx]).Expires := -1;
          end;
        end;
      end;
    end;
  finally
    vParts.Free;
  end;
end;

procedure TRALChatStore.SetPersistFile(const AValue: string);
begin
  if FPersistFile = AValue then
    Exit;
  // the old journal gets what is sealed before the name changes
  CloseJournal;
  FPersistFile := AValue;
  if (AValue <> '') and (ComponentState * [csLoading, csDesigning] = []) then
    OpenJournal;
end;

procedure TRALChatStore.Store(const AKey: StringRAL; const AValue: RawByteString;
  ATTL: Int64RAL; ANow: Int64RAL);
var
  vEntry: TRALStoreEntry;
  vIdx: Integer;
begin
  vIdx := FEntries.IndexOf(string(AKey));
  if vIdx >= 0 then
    vEntry := TRALStoreEntry(FEntries.Objects[vIdx])
  else
  begin
    vEntry := TRALStoreEntry.Create;
    FEntries.AddObject(string(AKey), vEntry);
  end;
  vEntry.Value := AValue;
  if ATTL > 0 then
    vEntry.Expires := ANow + ATTL
  else
    vEntry.Expires := 0;
end;

procedure TRALChatStore.Sweep(ANow: Int64RAL);
var
  vIdx: Integer;
  vEntry: TRALStoreEntry;
begin
  for vIdx := FEntries.Count - 1 downto 0 do
  begin
    vEntry := TRALStoreEntry(FEntries.Objects[vIdx]);
    if (vEntry.Expires <> 0) and (vEntry.Expires <= ANow) then
    begin
      vEntry.Free;
      FEntries.Delete(vIdx);
    end;
  end;
end;

procedure TRALChatStore.Sync(ATicket: Int64RAL);
var
  vSwap: TMemoryStream;
  vTarget: Int64RAL;
  vCompact, vOpen: Boolean;
begin
  if ATicket <= 0 then
    Exit;
  FSyncLock.Enter;
  try
    // a Sync that began after this record was sealed wrote it already
    if FSynced < ATicket then
    begin
      { everything sealed until now goes in this write: the threads waiting behind
        find their records written (group commit) }
      FLock.Enter;
      try
        vSwap := FPending;
        FPending := FWriting;
        FWriting := vSwap;
        vTarget := FSealed;
        vOpen := FJournaling;
      finally
        FLock.Leave;
      end;
      // closed meanwhile: nothing more goes to the file
      if not vOpen then
      begin
        FWriting.Clear;
        Exit;
      end;
      try
        if FJournal = nil then
          ReopenJournal;
        if FWriting.Size > 0 then
        begin
          // at the end of the last whole write: over what a failed one left
          FJournal.Position := FEnd;
          FJournal.WriteBuffer(FWriting.Memory^, FWriting.Size);
          SyncFile(FJournal);
          Inc(FEnd, FWriting.Size);
        end;
      except
        // the records wait for the next Sync, before the ones sealed meanwhile
        FLock.Enter;
        try
          FWriting.Seek(0, soEnd);
          AppendRest(FWriting, FPending, 0);
          vSwap := FPending;
          FPending := FWriting;
          FWriting := vSwap;
        finally
          FLock.Leave;
        end;
        FWriting.Clear;
        raise;
      end;
      FWriting.Clear;
      FSynced := vTarget;
    end;
    FLock.Enter;
    try
      vCompact := FCompactDue and FJournaling;
    finally
      FLock.Leave;
    end;
    if vCompact then
      Compact;
  finally
    FSyncLock.Leave;
  end;
end;

function TRALChatStore.TimeToLive(const AKey: StringRAL): Int64RAL;
var
  vEntry: TRALStoreEntry;
  vNow: Int64RAL;
begin
  FLock.Enter;
  try
    vNow := Current;
    vEntry := Live(AKey, vNow);
    if vEntry = nil then
      Result := -2
    else if vEntry.Expires = 0 then
      Result := -1
    else
      Result := vEntry.Expires - vNow;
  finally
    FLock.Leave;
  end;
end;

function TRALChatStore.WallNow: Int64RAL;
begin
  if Assigned(FWallClock) then
    Result := FWallClock()
  else
    Result := MilliSecondsBetween(RALDateTimeToGMT(SysUtils.Now), UnixDateDelta);
end;

procedure TRALChatStore.Wrote;
begin
  Inc(FWrites);
  if FWrites mod 1000 = 0 then
    Sweep(Current);
  // a compaction rewrites every key: it waits for as many writes as there are keys
  if FJournaling and (FCompactEvery > 0) and (FWrites >= FCompactEvery) and
     (FWrites >= FEntries.Count) then
    FCompactDue := True;
end;

end.
