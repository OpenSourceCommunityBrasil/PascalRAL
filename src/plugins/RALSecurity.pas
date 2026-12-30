{ Security plugins of the server: address lists, brute force, flood and path
  traversal. }
unit RALSecurity;

{$I ..\core\PascalRAL.inc}

{ Each protection is a plugin of its own (see RALPlugin), acting before the body
  of a request is decoded (ppValidate), and brute force also after the
  authentication (ppAuthResult), which an authentication plugin reports to it.
  A server carries none of them: an application links the ones it wants, as
  many as it wants - a second black list, a flood limit on one server and not
  on another.

  The white list is not a check but a pass: it marks the request as Trusted,
  and every protection below it leaves a trusted request alone. That is what
  "will always receive a response and won't be blocked" meant, and the reason
  it runs first. }

interface

uses
  Classes, SysUtils, DateUtils,
  RALTypes, RALConsts, RALTools, RALThreadSafe, RALPlugin, RALRequest, RALResponse;

const
  /// Default MaxEntries of the brute force and flood protections: 100000 clients.
  RALSecurityDefaultMaxEntries = 100000;
  /// Default IPv6Prefix of the protections that count per address: a /64.
  RALSecurityDefaultIPv6Prefix = 64;

type
  {$M+}
  /// When an address was last seen, per address, by the flood protection
  TRALClientList = class
  private
    FLastAccess: TDateTime;
  public
    constructor Create; virtual;
  published
    /// Moment of the client's last request.
    property LastAccess: TDateTime read FLastAccess write FLastAccess;
  end;
  {$M-}

  /// Failed tries of an address, kept by the brute force protection
  TRALClientBlockList = class(TRALClientList)
  private
    FNumTry: IntegerRAL;
  public
    constructor Create; override;
  published
    /// Failed attempts counted for the client.
    property NumTry: IntegerRAL read FNumTry write FNumTry;
  end;

  { The per-address state of a protection: TRALClientList objects (owned) by
    key, in 16 lists picked by a hash of the key, each with its own lock, so
    two requests wait for each other only when their keys share a list. At
    most MaxEntries keys (0 = no limit): a key that finds its list full takes
    the place of the one seen longest ago. }
  TRALAddressTable = class
  private
    FLists: array[0..15] of TRALStringListSafe;
    FMaxEntries: IntegerRAL;
  public
    constructor Create;
    destructor Destroy; override;

    /// Forgets every key.
    procedure Clear;
    /// Keys kept.
    function Count: IntegerRAL;
    /// Whether no key is kept, without a lock.
    function IsEmpty: boolean;
    /// The list (with its lock) that keeps AKey.
    function ListOf(const AKey: StringRAL): TRALStringListSafe;
    { Room for one more key in AList, which the caller holds locked: when it is
      full, the key touched longest ago (TRALStringListSafe.First) goes. }
    procedure MakeRoom(AList: TRALStringListSafe);
    /// Drops every key idle for AIdle ms or more.
    procedure PruneIdle(AIdle: Int64RAL; ANow: TDateTime);

    /// Most keys kept; 0 is no limit.
    property MaxEntries: IntegerRAL read FMaxEntries write FMaxEntries;
  end;

  /// Base of the plugins that hold a list of addresses
  TRALIPListPlugin = class(TRALPlugin)
  private
    FIPList: TStringList;
    /// IPList sorted, for the lookup of each request.
    FLookup: TRALStringListSafe;

    /// Rebuilds the lookup list from IPList.
    procedure IPListChanged(Sender: TObject);
    procedure SetIPList(AValue: TStringList);
  protected
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Whether AClientIP is in the list. Free when the list is empty
    function Contains(const AClientIP: StringRAL): boolean;
  published
    /// The addresses, one per line. Changing it takes effect at once
    property IPList: TStringList read FIPList write SetIPList;
  end;

  { Addresses that are always answered and never blocked: the request is
    marked Trusted, and the protections below leave it alone. }
  TRALWhiteListPlugin = class(TRALIPListPlugin)
  protected
    class function DefaultPriority: IntegerRAL; override;
  public
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  end;

  /// Addresses that are refused (403), unless a white list trusts them
  TRALBlackListPlugin = class(TRALIPListPlugin)
  protected
    class function DefaultPriority: IntegerRAL; override;
  public
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  end;

  { Counts failed authentications per address and refuses (403) an address
    with MaxTry failures, until ExpirationTime after its last try. What a
    failure is, the authenticator says (TRALServerPlugin.AttemptOf): a secret
    that was checked and refused - a wrong password, the JWT login included.
    No credentials at all, or a token that expired or was forged, count for
    nothing; an accepted secret clears the count. }
  TRALBruteForcePlugin = class(TRALPlugin)
  private
    /// Failed attempts per client (address or prefix).
    FBlocked: TRALAddressTable;
    FExpirationTime: IntegerRAL;
    FIPv4Prefix: IntegerRAL;
    FIPv6Prefix: IntegerRAL;
    /// Tick of the last prune of FBlocked.
    FLastPrune: Cardinal;
    FMaxTry: IntegerRAL;

    function GetBlockedCount: IntegerRAL;
    function GetMaxEntries: IntegerRAL;
    procedure SetMaxEntries(AValue: IntegerRAL);
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { ppAuthResult: an accepted secret clears the count, a refused one counts; the
      verdict stays as the authenticator gave it (a 403 stays 403). }
    procedure AuthAttempt(ARequest: TRALRequest; AResponse: TRALResponse;
      AAttempt: TRALAuthAttempt); override;
    /// The count of AClientIP, or nil
    function GetBlockClient(const AClientIP: StringRAL): TRALClientBlockList;
    /// Whether AClientIP reached MaxTry
    function IsBlocked(const AClientIP: StringRAL): boolean;
    /// Removes the counts idle for ExpirationTime or longer, at once
    procedure Prune;
    /// Prune at most once a second - what every request calls
    procedure PruneOnRequest;
    { One more failed try for AClientIP; True when it is the one that blocks
      the address. }
    function RegisterFailure(const AClientIP: StringRAL): boolean;
    /// Failed tries of AClientIP, zero when none
    function Tries(const AClientIP: StringRAL): IntegerRAL;
    /// Forgets AClientIP's failed tries
    procedure Unblock(const AClientIP: StringRAL);
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;

    /// Addresses with a count, bounded by ExpirationTime and MaxEntries
    property BlockedCount: IntegerRAL read GetBlockedCount;
  published
    { Milliseconds after the last failed try before the count is forgotten;
      zero keeps it forever. }
    property ExpirationTime: IntegerRAL read FExpirationTime write FExpirationTime;
    /// Leading bits of an IPv4 address that make one client (32: the address).
    property IPv4Prefix: IntegerRAL read FIPv4Prefix write FIPv4Prefix default 32;
    { Leading bits of an IPv6 address that make one client: a host is given a
      whole /64, and counting each address of it would let it guess forever }
    property IPv6Prefix: IntegerRAL read FIPv6Prefix write FIPv6Prefix
      default RALSecurityDefaultIPv6Prefix;
    { Clients counted at once; past it the one seen longest ago is forgotten.
      0 is no limit }
    property MaxEntries: IntegerRAL read GetMaxEntries write SetMaxEntries
      default RALSecurityDefaultMaxEntries;
    /// Failed tries that block an address (below 1 behaves as 1)
    property MaxTry: IntegerRAL read FMaxTry write FMaxTry;
  end;

  /// Refuses (403) an address that sends two requests closer than Interval
  TRALFloodPlugin = class(TRALPlugin)
  public const
    { The record of an address lives in one of this many lists, by a hash of
      the address: every request takes the lock of its own list only. }
    FloodStripes = 16;
  private
    { one lock for every request of every thread was the plugin's cost under
      load: the addresses are spread over FloodStripes lists, each with its
      lock, and two requests only wait for each other when their addresses
      share a list }
    FFlood: TRALAddressTable;
    FInterval: IntegerRAL;
    FIPv4Prefix: IntegerRAL;
    FIPv6Prefix: IntegerRAL;
    /// Tick of the last prune of the address list.
    FLastPrune: Cardinal;

    function GetFloodCount: IntegerRAL;
    function GetMaxEntries: IntegerRAL;
    procedure SetMaxEntries(AValue: IntegerRAL);
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Records a request of AClientIP; True when it came too soon
    function CheckFlood(const AClientIP: StringRAL): boolean;
    /// The record of AClientIP, or nil
    function GetClientList(const AClientIP: StringRAL): TRALClientList;
    /// Removes the addresses idle long enough not to be flooding, at once
    procedure Prune;
    /// Prune at most once a second - what every request calls
    procedure PruneOnRequest;
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;

    /// Addresses being watched, bounded by Prune and MaxEntries
    property FloodCount: IntegerRAL read GetFloodCount;
  published
    /// Milliseconds a request must wait after the previous one of its address
    property Interval: IntegerRAL read FInterval write FInterval;
    /// Leading bits of an IPv4 address that make one client (32: the address).
    property IPv4Prefix: IntegerRAL read FIPv4Prefix write FIPv4Prefix default 32;
    /// Leading bits of an IPv6 address that make one client (a host has a /64).
    property IPv6Prefix: IntegerRAL read FIPv6Prefix write FIPv6Prefix
      default RALSecurityDefaultIPv6Prefix;
    { Clients watched at once; past it the one seen longest ago is forgotten.
      0 is no limit }
    property MaxEntries: IntegerRAL read GetMaxEntries write SetMaxEntries
      default RALSecurityDefaultMaxEntries;
  end;

  { Refuses (403) a path that tries to climb out of its folder: a '..' or '.'
    segment encoded ('%2e%2e', '.%2e'), or split by '\' or an encoded slash,
    which FixRoute leaves for a module or a server behind to decode. The plain
    '../' never reaches it: FixRoute already resolved it. }
  TRALPathTraversalPlugin = class(TRALPlugin)
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  end;

  { Security headers every answer carries - see TRALSecurityHeader for the
    values. It runs first of all the plugins, so a 401, 403, 404 or 413
    carries them too; a route that sets one of them itself keeps its own
    value, and OnResponse sees them and may change them.
    rshContentSecurityPolicy forbids a page everything: leave it off on a
    server whose WebModule or Swagger serves pages. A 500 an engine answers
    for a body it could not decode carries none. }
  TRALSecurityHeadersPlugin = class(TRALPlugin)
  private
    FHeaders: TRALSecurityHeaders;
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    /// Empty (the default) sends none
    property Headers: TRALSecurityHeaders read FHeaders write FHeaders default [];
  end;

{ The client key of AIP for a protection that counts per client: the address
  cut to its first AIPv4Prefix (IPv4) or AIPv6Prefix (IPv6) bits, so every
  address of one /64 is one client. AIP itself when nothing is cut or it is
  not an address. }
function RALClientPrefix(const AIP: StringRAL; AIPv4Prefix, AIPv6Prefix: IntegerRAL): StringRAL;

implementation

type
  /// An address as 16 bytes; an IPv4 one as ::ffff:a.b.c.d.
  TRALAddressBytes = array[0..15] of Byte;

/// AText[AFrom..ATo] as the four bytes of an IPv4 address, at ABytes[AAt].
function ParseIPv4At(const AText: StringRAL; AFrom, ATo: IntegerRAL;
  var ABytes: TRALAddressBytes; AAt: IntegerRAL): boolean;
var
  vInt, vPart, vNum, vDigits: IntegerRAL;
begin
  Result := False;
  vPart := 0;
  vNum := 0;
  vDigits := 0;
  for vInt := AFrom to ATo + 1 do
    if (vInt > ATo) or (AText[vInt] = '.') then
    begin
      if (vDigits = 0) or (vPart > 3) then
        Exit;
      ABytes[AAt + vPart] := vNum;
      Inc(vPart);
      vNum := 0;
      vDigits := 0;
    end
    else if (AText[vInt] >= '0') and (AText[vInt] <= '9') then
    begin
      vNum := vNum * 10 + Ord(AText[vInt]) - Ord('0');
      Inc(vDigits);
      if (vDigits > 3) or (vNum > 255) then
        Exit;
    end
    else
      Exit;
  Result := vPart = 4;
end;

{ AIP as 16 bytes (IPv4 as ::ffff:a.b.c.d); brackets and a zone ('%eth0') are
  left out. False when it is not an address. }
function ParseAddress(const AIP: StringRAL; out ABytes: TRALAddressBytes): boolean;
var
  vFrom, vTo, vInt, vStart, vCount, vGap, vTail, vDigit: IntegerRAL;
  vWords: array[0..7] of IntegerRAL;
  vV4: TRALAddressBytes;
  vHasColon, vHasDot: boolean;
begin
  Result := False;
  FillChar(ABytes, SizeOf(ABytes), 0);
  vFrom := POSINISTR;
  vTo := RALHighStr(AIP);
  if (vTo >= vFrom) and (AIP[vFrom] = '[') then
  begin
    Inc(vFrom);
    if AIP[vTo] = ']' then
      Dec(vTo);
  end;
  vHasColon := False;
  for vInt := vFrom to vTo do
    if AIP[vInt] = '%' then
    begin
      vTo := vInt - 1;
      Break;
    end
    else if AIP[vInt] = ':' then
      vHasColon := True;
  if vTo < vFrom then
    Exit;
  if not vHasColon then
  begin
    ABytes[10] := $FF;
    ABytes[11] := $FF;
    Result := ParseIPv4At(AIP, vFrom, vTo, ABytes, 12);
    Exit;
  end;
  // groups of up to four hex digits, '::' once, an IPv4 address as the last two
  vCount := 0;
  vGap := -1;
  vInt := vFrom;
  if AIP[vInt] = ':' then
  begin
    if (vInt + 1 > vTo) or (AIP[vInt + 1] <> ':') then
      Exit;
    vGap := 0;
    Inc(vInt, 2);
  end;
  while vInt <= vTo do
  begin
    vStart := vInt;
    vHasDot := False;
    while (vInt <= vTo) and (AIP[vInt] <> ':') do
    begin
      if AIP[vInt] = '.' then
        vHasDot := True;
      Inc(vInt);
    end;
    if vHasDot then
    begin
      if (vInt <= vTo) or (vCount > 6) or not ParseIPv4At(AIP, vStart, vInt - 1, vV4, 0) then
        Exit;
      vWords[vCount] := (vV4[0] shl 8) or vV4[1];
      vWords[vCount + 1] := (vV4[2] shl 8) or vV4[3];
      Inc(vCount, 2);
      Break;
    end;
    if (vInt = vStart) or (vInt - vStart > 4) or (vCount = 8) then
      Exit;
    vWords[vCount] := 0;
    while vStart < vInt do
    begin
      case AIP[vStart] of
        '0'..'9': vDigit := Ord(AIP[vStart]) - Ord('0');
        'a'..'f': vDigit := Ord(AIP[vStart]) - Ord('a') + 10;
        'A'..'F': vDigit := Ord(AIP[vStart]) - Ord('A') + 10;
      else
        Exit;
      end;
      vWords[vCount] := vWords[vCount] * 16 + vDigit;
      Inc(vStart);
    end;
    Inc(vCount);
    if vInt <= vTo then
    begin
      Inc(vInt); // the ':'
      if vInt > vTo then
        Exit; // a single ':' at the end
      if AIP[vInt] = ':' then
      begin
        if vGap >= 0 then
          Exit;
        vGap := vCount;
        Inc(vInt);
      end;
    end;
  end;
  if ((vGap < 0) and (vCount <> 8)) or ((vGap >= 0) and (vCount > 7)) then
    Exit;
  if vGap < 0 then
    vGap := vCount;
  vTail := vCount - vGap;
  for vInt := 0 to vGap - 1 do
  begin
    ABytes[vInt * 2] := vWords[vInt] shr 8;
    ABytes[vInt * 2 + 1] := vWords[vInt] and $FF;
  end;
  for vInt := 0 to vTail - 1 do
  begin
    ABytes[(8 - vTail + vInt) * 2] := vWords[vGap + vInt] shr 8;
    ABytes[(8 - vTail + vInt) * 2 + 1] := vWords[vGap + vInt] and $FF;
  end;
  Result := True;
end;

function RALClientPrefix(const AIP: StringRAL; AIPv4Prefix, AIPv6Prefix: IntegerRAL): StringRAL;
const
  cHex: array[0..15] of AnsiChar = '0123456789abcdef';
var
  vBytes: TRALAddressBytes;
  vInt, vBits: IntegerRAL;
  vV4: boolean;
begin
  Result := AIP;
  { the common case costs one scan: an IPv4 address counted whole }
  if (AIPv4Prefix >= 32) and (Pos(StringRAL(':'), AIP) = 0) then
    Exit;
  if not ParseAddress(AIP, vBytes) then
    Exit;
  vV4 := (vBytes[10] = $FF) and (vBytes[11] = $FF);
  for vInt := 0 to 9 do
    if vBytes[vInt] <> 0 then
      vV4 := False;
  if vV4 then
  begin
    if AIPv4Prefix >= 32 then
      Exit;
    if AIPv4Prefix < 0 then
      AIPv4Prefix := 0;
    vBits := 96 + AIPv4Prefix;
  end
  else
  begin
    if AIPv6Prefix >= 128 then
      Exit;
    if AIPv6Prefix < 0 then
      AIPv6Prefix := 0;
    vBits := AIPv6Prefix;
  end;
  for vInt := 0 to 15 do
    if vInt * 8 >= vBits then
      vBytes[vInt] := 0
    else if vInt * 8 + 8 > vBits then
      vBytes[vInt] := vBytes[vInt] and Byte($FF shl (8 - (vBits - vInt * 8)));
  if vV4 then
    Result := StringRAL(IntToStr(vBytes[12]) + '.' + IntToStr(vBytes[13]) + '.' +
      IntToStr(vBytes[14]) + '.' + IntToStr(vBytes[15]) + '/' + IntToStr(AIPv4Prefix))
  else
  begin
    SetLength(Result, 32);
    for vInt := 0 to 15 do
    begin
      Result[POSINISTR + vInt * 2] := cHex[vBytes[vInt] shr 4];
      Result[POSINISTR + vInt * 2 + 1] := cHex[vBytes[vInt] and 15];
    end;
    Result := Result + '/' + StringRAL(IntToStr(vBits));
  end;
end;

{ Drops every entry idle for AIdle ms or more, the objects included, under a
  single acquisition of the list's lock. }
procedure PruneIdle(AList: TRALStringListSafe; AIdle: Int64RAL; ANow: TDateTime);
var
  vEntry, vNext: IntegerRAL;
begin
  { every entry, not only the oldest ones: a clock set back puts a newer
    LastAccess before an older one }
  AList.Lock;
  try
    vEntry := AList.First;
    while vEntry >= 0 do
    begin
      vNext := AList.Next(vEntry);
      if MilliSecondsBetween(ANow,
           TRALClientList(AList.Objects[vEntry]).LastAccess) >= AIdle then
        AList.Delete(vEntry, True);
      vEntry := vNext;
    end;
  finally
    AList.Unlock;
  end;
end;

{ True at most once per second per ALast. The stamp is 32 bits, read and
  written whole on every CPU; two threads that both see a new second both
  prune, each under the list's lock, which is harmless. An expiration is
  minutes long: a second of slack costs nothing }
function NewSecond(var ALast: Cardinal): boolean;
var
  vSecond: Cardinal;
begin
  vSecond := Cardinal(Trunc(Now * SecsPerDay));
  Result := vSecond <> ALast;
  if Result then
    ALast := vSecond;
end;

/// Refuses the request and tells the server a client was blocked.
procedure RefuseBlocked(APlugin: TRALServerPlugin; ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  if APlugin.Host <> nil then
    APlugin.Host.ClientBlocked(ARequest.ClientInfo.IP);
  AResponse.Answer(HTTP_Forbidden);
end;

{ a failure seen by another protection also counts as a failed try, as it did
  when all of them shared one list }
procedure CountFailure(APlugin: TRALServerPlugin; const AClientIP: StringRAL);
var
  vBrute: TRALServerPlugin;
begin
  if APlugin.Host = nil then
    Exit;
  vBrute := APlugin.Host.FindPlugin(TRALBruteForcePlugin);
  if vBrute <> nil then
    TRALBruteForcePlugin(vBrute).RegisterFailure(AClientIP);
end;

{ TRALAddressTable }

constructor TRALAddressTable.Create;
var
  vInt: IntegerRAL;
begin
  inherited Create;
  for vInt := 0 to High(FLists) do
    FLists[vInt] := TRALStringListSafe.Create;
end;

destructor TRALAddressTable.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to High(FLists) do
  begin
    FLists[vInt].Clear(True);
    FreeAndNil(FLists[vInt]);
  end;
  inherited Destroy;
end;

procedure TRALAddressTable.Clear;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to High(FLists) do
    FLists[vInt].Clear(True);
end;

function TRALAddressTable.Count: IntegerRAL;
var
  vInt: IntegerRAL;
begin
  Result := 0;
  for vInt := 0 to High(FLists) do
    Inc(Result, FLists[vInt].Count);
end;

function TRALAddressTable.IsEmpty: boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  for vInt := 0 to High(FLists) do
    if not FLists[vInt].IsEmpty then
      Exit;
  Result := True;
end;

function TRALAddressTable.ListOf(const AKey: StringRAL): TRALStringListSafe;
var
  vHash: Cardinal;
  vInt: IntegerRAL;
begin
  { the last bytes of an address are the ones that vary between clients of
    one network; a sum of all of them is plenty for sixteen lists }
  vHash := 0;
  for vInt := POSINISTR to RALHighStr(AKey) do
    vHash := (vHash * 31 + Ord(AKey[vInt])) and $FFFFFF;
  Result := FLists[vHash mod Cardinal(Length(FLists))];
end;

procedure TRALAddressTable.MakeRoom(AList: TRALStringListSafe);
var
  vCap: IntegerRAL;
begin
  if FMaxEntries <= 0 then
    Exit;
  { the entries are in the order they were last touched, and every change of
    LastAccess touches its entry: the first one is the oldest }
  vCap := (FMaxEntries + High(FLists)) div Length(FLists);
  while AList.Count >= vCap do
    AList.Delete(AList.First, True);
end;

procedure TRALAddressTable.PruneIdle(AIdle: Int64RAL; ANow: TDateTime);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to High(FLists) do
    if not FLists[vInt].IsEmpty then
      RALSecurity.PruneIdle(FLists[vInt], AIdle, ANow);
end;

{ TRALClientList }

constructor TRALClientList.Create;
begin
  FLastAccess := Now;
end;

{ TRALClientBlockList }

constructor TRALClientBlockList.Create;
begin
  inherited Create;
  FNumTry := 0;
end;

{ TRALIPListPlugin }

constructor TRALIPListPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLookup := TRALStringListSafe.Create;
  FIPList := TStringList.Create;
  FIPList.OnChange := {$IFDEF FPC}@{$ENDIF}IPListChanged;
end;

destructor TRALIPListPlugin.Destroy;
begin
  FreeAndNil(FIPList);
  FreeAndNil(FLookup);
  inherited Destroy;
end;

function TRALIPListPlugin.Contains(const AClientIP: StringRAL): boolean;
begin
  { IsEmpty reads the count without taking the lock: an empty list, the
    default, costs nothing on a path every request walks }
  Result := (not FLookup.IsEmpty) and FLookup.Exists(AClientIP);
end;

procedure TRALIPListPlugin.IPListChanged(Sender: TObject);
var
  vInt: IntegerRAL;
begin
  FLookup.Clear;
  for vInt := 0 to Pred(FIPList.Count) do
    if Trim(FIPList.Strings[vInt]) <> '' then
      FLookup.Add(StringRAL(Trim(FIPList.Strings[vInt])));
end;

function TRALIPListPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
end;

procedure TRALIPListPlugin.SetIPList(AValue: TStringList);
begin
  if AValue = FIPList then
    Exit;
  if AValue = nil then
    FIPList.Clear
  else
    FIPList.Assign(AValue);
end;

{ TRALWhiteListPlugin }

class function TRALWhiteListPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityWhiteList;
end;

procedure TRALWhiteListPlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  if Contains(ARequest.ClientInfo.IP) then
    ARequest.Trusted := True;
end;

{ TRALBlackListPlugin }

class function TRALBlackListPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityBlackList;
end;

procedure TRALBlackListPlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  if (not ARequest.Trusted) and Contains(ARequest.ClientInfo.IP) then
    AResponse.Answer(HTTP_Forbidden);
end;

{ TRALBruteForcePlugin }

constructor TRALBruteForcePlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FBlocked := TRALAddressTable.Create;
  FBlocked.MaxEntries := RALSecurityDefaultMaxEntries;
  FExpirationTime := 30 * 60 * 1000; // 30 minutes
  FIPv4Prefix := 32;
  FIPv6Prefix := RALSecurityDefaultIPv6Prefix;
  FMaxTry := 3;
end;

destructor TRALBruteForcePlugin.Destroy;
begin
  FreeAndNil(FBlocked);
  inherited Destroy;
end;

procedure TRALBruteForcePlugin.AuthAttempt(ARequest: TRALRequest;
  AResponse: TRALResponse; AAttempt: TRALAuthAttempt);
begin
  case AAttempt of
    { only an accepted secret clears the count: a request to an open route does not }
    raaPassed:
      Unblock(ARequest.ClientInfo.IP);
    { OnClientBlock says a client WAS blocked: once, on the try that does it }
    raaFailed:
      if (not ARequest.Trusted) and RegisterFailure(ARequest.ClientInfo.IP) and
         (Host <> nil) then
        Host.ClientBlocked(ARequest.ClientInfo.IP);
  end;
end;

class function TRALBruteForcePlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityBruteForce;
end;

function TRALBruteForcePlugin.GetBlockClient(const AClientIP: StringRAL): TRALClientBlockList;
var
  vKey: StringRAL;
begin
  vKey := RALClientPrefix(AClientIP, FIPv4Prefix, FIPv6Prefix);
  Result := TRALClientBlockList(FBlocked.ListOf(vKey).ObjectByItem(vKey));
end;

function TRALBruteForcePlugin.GetBlockedCount: IntegerRAL;
begin
  Result := FBlocked.Count;
end;

function TRALBruteForcePlugin.GetMaxEntries: IntegerRAL;
begin
  Result := FBlocked.MaxEntries;
end;

procedure TRALBruteForcePlugin.SetMaxEntries(AValue: IntegerRAL);
begin
  FBlocked.MaxEntries := AValue;
end;

function TRALBruteForcePlugin.IsBlocked(const AClientIP: StringRAL): boolean;
var
  vMax: IntegerRAL;
begin
  { blocked only from MaxTry failed tries on: the list holds every address that
    failed once, and testing membership alone locked it out at the first wrong
    password, whatever MaxTry said }
  if FBlocked.IsEmpty then
    Exit(False);
  vMax := FMaxTry;
  if vMax < 1 then
    vMax := 1;
  Result := Tries(AClientIP) >= vMax;
end;

function TRALBruteForcePlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate, ppAuthResult];
end;

procedure TRALBruteForcePlugin.Prune;
begin
  { expiration decides, zero means never; free when there is nothing counted }
  if (FExpirationTime <= 0) or FBlocked.IsEmpty then
    Exit;
  FBlocked.PruneIdle(FExpirationTime, Now);
end;

procedure TRALBruteForcePlugin.PruneOnRequest;
begin
  { nothing counted - the default and the common case - costs one read and
    no lock }
  if (FExpirationTime <= 0) or FBlocked.IsEmpty then
    Exit;
  if NewSecond(FLastPrune) then
    Prune;
end;

function TRALBruteForcePlugin.RegisterFailure(const AClientIP: StringRAL): boolean;
var
  vBlock: TRALClientBlockList;
  vStripe: TRALStringListSafe;
  vEntry, vMax: IntegerRAL;
  vKey: StringRAL;
begin
  vMax := FMaxTry;
  if vMax < 1 then
    vMax := 1;
  vKey := RALClientPrefix(AClientIP, FIPv4Prefix, FIPv6Prefix);
  vStripe := FBlocked.ListOf(vKey);
  { the whole check-and-insert under one lock, or two threads lose a count }
  vStripe.Lock;
  try
    vEntry := vStripe.Find(vKey);
    if vEntry >= 0 then
    begin
      vBlock := TRALClientBlockList(vStripe.Objects[vEntry]);
      // LastAccess changes below: the entry moves to the newest end
      vStripe.Touch(vEntry);
    end
    else
    begin
      FBlocked.MakeRoom(vStripe);
      vBlock := TRALClientBlockList.Create;
      vStripe.Insert(vKey, vBlock);
    end;

    vBlock.NumTry := vBlock.NumTry + 1;
    Result := vBlock.NumTry = vMax;
    { the expiration counts from the last failed try: who keeps trying stays
      blocked, who stopped is forgiven in time }
    vBlock.LastAccess := Now;
  finally
    vStripe.Unlock;
  end;
end;

function TRALBruteForcePlugin.Tries(const AClientIP: StringRAL): IntegerRAL;
var
  vStripe: TRALStringListSafe;
  vEntry: IntegerRAL;
  vKey: StringRAL;
begin
  Result := 0;
  if FBlocked.IsEmpty then
    Exit;
  vKey := RALClientPrefix(AClientIP, FIPv4Prefix, FIPv6Prefix);
  vStripe := FBlocked.ListOf(vKey);
  if vStripe.IsEmpty then
    Exit;
  { NumTry read under the lock: the moment it is let go, the entry can be
    pruned or unblocked by another request - and its object freed }
  vStripe.Lock;
  try
    vEntry := vStripe.Find(vKey);
    if vEntry >= 0 then
      Result := TRALClientBlockList(vStripe.Objects[vEntry]).NumTry;
  finally
    vStripe.Unlock;
  end;
end;

procedure TRALBruteForcePlugin.Unblock(const AClientIP: StringRAL);
var
  vKey: StringRAL;
begin
  { runs on every accepted login: with nothing counted, the normal state of a
    server, it must not take a lock }
  if FBlocked.IsEmpty then
    Exit;
  vKey := RALClientPrefix(AClientIP, FIPv4Prefix, FIPv6Prefix);
  FBlocked.ListOf(vKey).Remove(vKey, True);
end;

procedure TRALBruteForcePlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  PruneOnRequest;
  if (not ARequest.Trusted) and IsBlocked(ARequest.ClientInfo.IP) then
    AResponse.Answer(HTTP_Forbidden);
end;

{ TRALFloodPlugin }

constructor TRALFloodPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FFlood := TRALAddressTable.Create;
  FFlood.MaxEntries := RALSecurityDefaultMaxEntries;
  FInterval := 30; // milliseconds
  FIPv4Prefix := 32;
  FIPv6Prefix := RALSecurityDefaultIPv6Prefix;
end;

destructor TRALFloodPlugin.Destroy;
begin
  FreeAndNil(FFlood);
  inherited Destroy;
end;

function TRALFloodPlugin.GetMaxEntries: IntegerRAL;
begin
  Result := FFlood.MaxEntries;
end;

procedure TRALFloodPlugin.SetMaxEntries(AValue: IntegerRAL);
begin
  FFlood.MaxEntries := AValue;
end;

function TRALFloodPlugin.CheckFlood(const AClientIP: StringRAL): boolean;
var
  vFlood: TRALClientList;
  vStripe: TRALStringListSafe;
  vEntry: IntegerRAL;
  vNow, vLastAccess: TDateTime;
  vKey: StringRAL;
begin
  { check-and-insert under one lock, and the previous access read and replaced
    inside it: two simultaneous requests must not measure against a value one
    of them already overwrote }
  vNow := Now;
  vKey := RALClientPrefix(AClientIP, FIPv4Prefix, FIPv6Prefix);
  vStripe := FFlood.ListOf(vKey);
  vStripe.Lock;
  try
    vEntry := vStripe.Find(vKey);
    if vEntry >= 0 then
    begin
      vFlood := TRALClientList(vStripe.Objects[vEntry]);
      vLastAccess := vFlood.LastAccess;
      // LastAccess changes below: the entry moves to the newest end
      vStripe.Touch(vEntry);
    end
    else
    begin
      FFlood.MakeRoom(vStripe);
      vFlood := TRALClientList.Create;
      vStripe.Insert(vKey, vFlood);
      { an address seen for the first time has no interval to measure }
      vLastAccess := 0;
    end;
    vFlood.LastAccess := vNow;
  finally
    vStripe.Unlock;
  end;

  Result := (vLastAccess <> 0) and
    (MilliSecondsBetween(vNow, vLastAccess) <= FInterval);
end;

class function TRALFloodPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityFlood;
end;

function TRALFloodPlugin.GetClientList(const AClientIP: StringRAL): TRALClientList;
var
  vKey: StringRAL;
begin
  vKey := RALClientPrefix(AClientIP, FIPv4Prefix, FIPv6Prefix);
  Result := TRALClientList(FFlood.ListOf(vKey).ObjectByItem(vKey));
end;

function TRALFloodPlugin.GetFloodCount: IntegerRAL;
begin
  Result := FFlood.Count;
end;

function TRALFloodPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
end;

procedure TRALFloodPlugin.Prune;
var
  vIdle: Int64RAL;
begin
  { an entry matters for Interval after its last access: one idle for a minute
    (or a generous multiple of the interval) is dropped }
  vIdle := 60000;
  if Int64RAL(FInterval) * 10 > vIdle then
    vIdle := Int64RAL(FInterval) * 10;
  FFlood.PruneIdle(vIdle, Now);
end;

procedure TRALFloodPlugin.PruneOnRequest;
begin
  if NewSecond(FLastPrune) then
    Prune;
end;

procedure TRALFloodPlugin.ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  PruneOnRequest;
  if ARequest.Trusted then
    Exit;
  { a flood refusal is a rate, not a guess: 403 and OnClientBlock, nothing
    counted toward brute force }
  if CheckFlood(ARequest.ClientInfo.IP) then
    RefuseBlocked(Self, ARequest, AResponse);
end;

{ TRALPathTraversalPlugin }

class function TRALPathTraversalPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityPathTraversal;
end;

function TRALPathTraversalPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
end;

procedure TRALPathTraversalPlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  { a trusted address is not counted, but a route climbing out of its folder
    is refused whoever sends it }
  if RALHasDotSegment(ARequest.Query) then
  begin
    if not ARequest.Trusted then
      CountFailure(Self, ARequest.ClientInfo.IP);
    RefuseBlocked(Self, ARequest, AResponse);
  end;
end;

{ TRALSecurityHeadersPlugin }

class function TRALSecurityHeadersPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPrioritySecurityHeaders;
end;

function TRALSecurityHeadersPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
end;

procedure TRALSecurityHeadersPlugin.ValidateRequest(ARequest: TRALRequest;
  AResponse: TRALResponse);
begin
  if FHeaders = [] then
    Exit;
  if rshContentTypeOptions in FHeaders then
    AResponse.Params.AddParam('X-Content-Type-Options', 'nosniff', rpkHEADER);
  if rshFrameOptions in FHeaders then
    AResponse.Params.AddParam('X-Frame-Options', 'DENY', rpkHEADER);
  if rshReferrerPolicy in FHeaders then
    AResponse.Params.AddParam('Referrer-Policy', 'no-referrer', rpkHEADER);
  { a browser ignores it over plain http (RFC 6797 8.1), and a server behind
    a proxy that terminates TLS is told nothing here - the proxy sends it.
    HttpVersion is the scheme, which every engine fills from its SSL }
  if (rshStrictTransport in FHeaders) and RALSameName(ARequest.HttpVersion, 'HTTPS') then
    AResponse.Params.AddParam('Strict-Transport-Security', 'max-age=31536000', rpkHEADER);
  if rshContentSecurityPolicy in FHeaders then
    AResponse.Params.AddParam('Content-Security-Policy',
      'default-src ''none''; frame-ancestors ''none''', rpkHEADER);
end;

end.
