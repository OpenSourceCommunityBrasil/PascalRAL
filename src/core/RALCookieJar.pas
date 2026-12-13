/// A cookie jar of RAL's own (RFC 6265) for the client engines whose library keeps none.
unit RALCookieJar;

{$I PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes;

type
  /// A copy of one cookie of the jar, as TRALCookieJar.Info gives it.
  TRALCookieInfo = record
    /// Name of the cookie.
    Name: StringRAL;
    /// Value of the cookie.
    Value: StringRAL;
    /// Domain the cookie belongs to: the host itself for a host-only cookie.
    Domain: StringRAL;
    /// Path the cookie belongs to.
    Path: StringRAL;
    /// Expiry in UTC; 0 for a session cookie.
    Expires: TDateTime;
    /// True when the cookie goes only over a secure transport.
    Secure: boolean;
    /// True when the server marked the cookie HttpOnly (kept, never acted on).
    HttpOnly: boolean;
    /// True when only the exact host receives the cookie (no Domain attribute).
    HostOnly: boolean;
    /// Value of the SameSite attribute, empty when there was none (kept only).
    SameSite: StringRAL;
  end;

  { Stores the cookies servers set and gives back those that match a URL, by the
    rules of RFC 6265 section 5: domain and path matching (5.1.3, 5.1.4), the
    date of Expires (5.1.1), Max-Age over Expires, a Max-Age of 0 or a past date
    deleting, host-only cookies, Secure. There is no public suffix list: a
    Domain that is a single label is refused, and one the host does not match.
    A secure transport is https, wss, inproc and a loopback host. Every call is
    thread safe. }
  TRALCookieJar = class
  private
    /// The cookies, as internal entries.
    FItems: TList;
    /// Guards FItems.
    FLock: TCriticalSection;
    /// Most cookies kept for one domain.
    FMaxPerDomain: IntegerRAL;
    /// Most cookies kept in all.
    FMaxTotal: IntegerRAL;
    /// Counter that orders the cookies by arrival.
    FSequence: Int64RAL;
    /// Drops what is expired at ANow; the caller holds FLock.
    procedure DropExpired(ANow: TDateTime);
    /// Drops the oldest cookies while a limit is exceeded; the caller holds FLock.
    procedure EnforceLimits(const ADomain: StringRAL);
    /// Index of the cookie with that key, -1 when none; the caller holds FLock.
    function IndexOfKey(const AName, ADomain, APath: StringRAL): IntegerRAL;
  public
    constructor Create;
    destructor Destroy; override;

    /// Removes every cookie.
    procedure Clear;
    /// Removes the cookies that expired.
    procedure ClearExpired;
    /// Number of cookies kept.
    function Count: IntegerRAL;
    { The Cookie header text for AURL: "name=value; name=value", the longest
      path first. Empty when no cookie matches. }
    function CookieHeader(const AURL: StringRAL): StringRAL;
    { Copies the cookie at AIndex (0 to Count - 1) into AInfo; False when there
      is none. }
    function Info(AIndex: IntegerRAL; out AInfo: TRALCookieInfo): boolean;
    { Fills ACookies with the "name=value" lines of the cookies that match AURL
      (scheme, host and path), the longest path first, then the oldest. ANow
      (UTC; 0 = the clock) says which cookies have expired. }
    procedure Match(const AURL: StringRAL; ACookies: TStrings; ANow: TDateTime = 0);
    { Files a Set-Cookie line that came in the answer of AURL. Returns False
      when the cookie is refused (no name=value, a Domain that does not match,
      a Secure cookie from an insecure transport, too large). A line that
      deletes a cookie returns True. ANow (UTC; 0 = the clock) is the time of
      the answer. }
    function Store(const AURL, ASetCookie: StringRAL; ANow: TDateTime = 0): boolean;
    /// Files each Set-Cookie line of ALines, the answer of AURL.
    procedure StoreLines(const AURL: StringRAL; ALines: TStrings; ANow: TDateTime = 0);

    { Most cookies kept for one domain; the oldest goes past it. Browsers keep 50. }
    property MaxPerDomain: IntegerRAL read FMaxPerDomain write FMaxPerDomain;
    { Most cookies kept in all; the oldest goes past it. Browsers keep 3000. }
    property MaxTotal: IntegerRAL read FMaxTotal write FMaxTotal;
  end;

{ Reads a cookie date (RFC 6265 5.1.1, any of the common spellings) into UTC;
  False when it is not a date. }
function RALTryCookieDate(const AText: StringRAL; out AUtc: TDateTime): boolean;

{ The URL a redirect to ALocation (absolute, scheme-relative, absolute path or
  relative path) reaches from ABase; dot segments stay as written. }
function RALCookieResolveURL(const ABase, ALocation: StringRAL): StringRAL;

implementation

uses
  RALTools;

const
  cMaxNameValue = 4096;
  cMaxAttribute = 1024;
  cMaxAgeSeconds = 3153600000; // 100 years
  cMonths = 'janfebmaraprmayjunjulaugsepoctnovdec';

type
  { One stored cookie. }
  TCookieEntry = class
  public
    Info: TRALCookieInfo;
    Persistent: boolean;
    Sequence: Int64RAL;
  end;

function AsciiLower(const AText: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := AText;
  for vInt := 1 to Length(Result) do
    if (Result[vInt] >= 'A') and (Result[vInt] <= 'Z') then
      Result[vInt] := AnsiChar(Ord(Result[vInt]) + 32);
end;

function NowUtc: TDateTime;
begin
  Result := RALDateTimeToGMT(Now);
end;

function IsIPHost(const AHost: StringRAL): boolean;
var
  vInt: IntegerRAL;
begin
  if Pos(':', string(AHost)) > 0 then
  begin
    Result := True;
    Exit;
  end;
  Result := AHost <> '';
  for vInt := 1 to Length(AHost) do
    if not (AHost[vInt] in ['0'..'9', '.']) then
    begin
      Result := False;
      Exit;
    end;
end;

function IsLoopback(const AHost: StringRAL): boolean;
begin
  Result := (AHost = 'localhost') or (AHost = '::1') or (AHost = '127.0.0.1') or
    (Copy(AHost, 1, 4) = '127.') and IsIPHost(AHost);
end;

{ Scheme, host (lower case, no brackets or port) and path (no query) of AURL. }
function SplitURL(const AURL: StringRAL; out AScheme, AHost, APath: StringRAL): boolean;
var
  vPos, vInt, vEnd: IntegerRAL;
  vRest, vAuth: StringRAL;
begin
  Result := False;
  AScheme := '';
  AHost := '';
  APath := '/';
  vPos := Pos('://', string(AURL));
  if vPos < 2 then
    Exit;
  AScheme := AsciiLower(Copy(AURL, 1, vPos - 1));
  vRest := Copy(AURL, vPos + 3, MaxInt);
  vEnd := Length(vRest) + 1;
  for vInt := 1 to Length(vRest) do
    if vRest[vInt] in ['/', '?', '#'] then
    begin
      vEnd := vInt;
      Break;
    end;
  vAuth := Copy(vRest, 1, vEnd - 1);
  vRest := Copy(vRest, vEnd, MaxInt);
  // the path alone: up to the query or the fragment
  for vInt := 1 to Length(vRest) do
    if vRest[vInt] in ['?', '#'] then
    begin
      vRest := Copy(vRest, 1, vInt - 1);
      Break;
    end;
  if (vRest <> '') and (vRest[1] = '/') then
    APath := vRest;
  // user info
  for vInt := Length(vAuth) downto 1 do
    if vAuth[vInt] = '@' then
    begin
      vAuth := Copy(vAuth, vInt + 1, MaxInt);
      Break;
    end;
  if (vAuth <> '') and (vAuth[1] = '[') then
  begin
    vPos := Pos(']', string(vAuth));
    if vPos > 0 then
      AHost := Copy(vAuth, 2, vPos - 2)
    else
      AHost := Copy(vAuth, 2, MaxInt);
  end
  else
  begin
    vPos := Pos(':', string(vAuth));
    if vPos > 0 then
      AHost := Copy(vAuth, 1, vPos - 1)
    else
      AHost := vAuth;
  end;
  AHost := AsciiLower(AHost);
  // a trailing dot names the same host
  if (Length(AHost) > 1) and (AHost[Length(AHost)] = '.') then
    Delete(AHost, Length(AHost), 1);
  Result := AHost <> '';
end;

function SecureTransport(const AScheme, AHost: StringRAL): boolean;
begin
  Result := (AScheme = 'https') or (AScheme = 'wss') or (AScheme = 'inproc') or
    IsLoopback(AHost);
end;

{ RFC 6265 5.1.3 }
function DomainMatches(const AHost, ADomain: StringRAL): boolean;
var
  vLen, vDLen: IntegerRAL;
begin
  if AHost = ADomain then
  begin
    Result := True;
    Exit;
  end;
  vLen := Length(AHost);
  vDLen := Length(ADomain);
  Result := (vLen > vDLen) and (vDLen > 0) and
    (Copy(AHost, vLen - vDLen + 1, vDLen) = ADomain) and
    (AHost[vLen - vDLen] = '.') and (not IsIPHost(AHost));
end;

{ RFC 6265 5.1.4 }
function PathMatches(const ARequestPath, ACookiePath: StringRAL): boolean;
var
  vLen: IntegerRAL;
begin
  vLen := Length(ACookiePath);
  if ARequestPath = ACookiePath then
    Result := True
  else
    Result := (Copy(ARequestPath, 1, vLen) = ACookiePath) and
      ((ACookiePath[vLen] = '/') or (ARequestPath[vLen + 1] = '/'));
end;

{ RFC 6265 5.1.4: the default path of a cookie with no usable Path. }
function DefaultPath(const ARequestPath: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := '/';
  if (ARequestPath = '') or (ARequestPath[1] <> '/') then
    Exit;
  for vInt := Length(ARequestPath) downto 1 do
    if ARequestPath[vInt] = '/' then
    begin
      if vInt > 1 then
        Result := Copy(ARequestPath, 1, vInt - 1);
      Exit;
    end;
end;

{ Reads up to AMax digits at the start of AText; ACount is how many. }
function LeadDigits(const AText: StringRAL; AMax: IntegerRAL; out AValue,
  ACount: IntegerRAL): boolean;
begin
  AValue := 0;
  ACount := 0;
  while (ACount < Length(AText)) and (AText[ACount + 1] in ['0'..'9']) do
  begin
    Inc(ACount);
    if ACount <= AMax then
      AValue := AValue * 10 + Ord(AText[ACount]) - Ord('0');
  end;
  Result := (ACount > 0) and (ACount <= AMax);
end;

function RALTryCookieDate(const AText: StringRAL; out AUtc: TDateTime): boolean;
var
  vTokens: TStringList;
  vInt, vPos, vA, vB, vC, vN, vN2: IntegerRAL;
  vTok, vRest: StringRAL;
  vHour, vMin, vSec, vDay, vMonth, vYear: IntegerRAL;
  vHasTime, vHasDay, vHasMonth, vHasYear: boolean;
  vDate, vTime: TDateTime;

  function IsDelimiter(AChar: AnsiChar): boolean;
  begin
    Result := (AChar = #9) or ((AChar >= #32) and (AChar <= '/')) or
      ((AChar >= ';') and (AChar <= '@')) or ((AChar >= '[') and (AChar <= '`')) or
      ((AChar >= '{') and (AChar <= '~'));
  end;

begin
  Result := False;
  AUtc := 0;
  vHour := 0;
  vMin := 0;
  vSec := 0;
  vDay := 0;
  vMonth := 0;
  vYear := 0;
  vHasTime := False;
  vHasDay := False;
  vHasMonth := False;
  vHasYear := False;
  vTokens := TStringList.Create;
  try
    vA := 1;
    for vInt := 1 to Length(AText) + 1 do
      if (vInt > Length(AText)) or IsDelimiter(AText[vInt]) then
      begin
        if vInt > vA then
          vTokens.Add(string(Copy(AText, vA, vInt - vA)));
        vA := vInt + 1;
      end;

    for vInt := 0 to vTokens.Count - 1 do
    begin
      vTok := StringRAL(vTokens[vInt]);
      if (not vHasTime) and LeadDigits(vTok, 2, vA, vN) and
         (Copy(vTok, vN + 1, 1) = ':') then
      begin
        vRest := Copy(vTok, vN + 2, MaxInt);
        if LeadDigits(vRest, 2, vB, vN2) and (Copy(vRest, vN2 + 1, 1) = ':') then
        begin
          vRest := Copy(vRest, vN2 + 2, MaxInt);
          if LeadDigits(vRest, 2, vC, vN2) and
             ((Length(vRest) = vN2) or (not (vRest[vN2 + 1] in ['0'..'9']))) then
          begin
            vHour := vA;
            vMin := vB;
            vSec := vC;
            vHasTime := True;
            Continue;
          end;
        end;
      end;
      if (not vHasDay) and LeadDigits(vTok, 2, vA, vN) and
         ((Length(vTok) = vN) or (not (vTok[vN + 1] in ['0'..'9']))) then
      begin
        vDay := vA;
        vHasDay := True;
        Continue;
      end;
      if (not vHasMonth) and (Length(vTok) >= 3) then
      begin
        vPos := Pos(string(AsciiLower(Copy(vTok, 1, 3))), cMonths);
        if (vPos > 0) and ((vPos - 1) mod 3 = 0) then
        begin
          vMonth := (vPos - 1) div 3 + 1;
          vHasMonth := True;
          Continue;
        end;
      end;
      if (not vHasYear) and LeadDigits(vTok, 4, vA, vN) and (vN >= 2) and
         ((Length(vTok) = vN) or (not (vTok[vN + 1] in ['0'..'9']))) then
      begin
        vYear := vA;
        vHasYear := True;
        Continue;
      end;
    end;
  finally
    vTokens.Free;
  end;

  if not (vHasTime and vHasDay and vHasMonth and vHasYear) then
    Exit;
  if (vYear >= 70) and (vYear <= 99) then
    vYear := vYear + 1900
  else if (vYear >= 0) and (vYear <= 69) then
    vYear := vYear + 2000;
  if (vDay < 1) or (vDay > 31) or (vYear < 1601) or (vHour > 23) or (vMin > 59) or
     (vSec > 59) then
    Exit;
  if not TryEncodeDate(vYear, vMonth, vDay, vDate) then
    Exit;
  if not TryEncodeTime(vHour, vMin, vSec, 0, vTime) then
    Exit;
  AUtc := vDate + vTime;
  Result := True;
end;

function RALCookieResolveURL(const ABase, ALocation: StringRAL): StringRAL;
var
  vPos, vInt, vEnd: IntegerRAL;
  vOrigin, vPath: StringRAL;
begin
  Result := ALocation;
  vPos := Pos('://', string(ABase));
  if vPos < 2 then
    Exit;
  vPos := vPos + 3;
  vEnd := Length(ABase) + 1;
  for vInt := vPos to Length(ABase) do
    if ABase[vInt] in ['/', '?', '#'] then
    begin
      vEnd := vInt;
      Break;
    end;
  vOrigin := Copy(ABase, 1, vEnd - 1);
  if (Pos('://', string(ALocation)) > 1) and
     (Pos('/', string(ALocation)) > Pos('://', string(ALocation))) then
    Exit;
  if Copy(ALocation, 1, 2) = '//' then
  begin
    Result := Copy(ABase, 1, vPos - 4) + ':' + ALocation;
    Exit;
  end;
  if Copy(ALocation, 1, 1) = '/' then
  begin
    Result := vOrigin + ALocation;
    Exit;
  end;
  // a relative path: from the last slash of the base path
  vPath := Copy(ABase, vEnd, MaxInt);
  for vInt := 1 to Length(vPath) do
    if vPath[vInt] in ['?', '#'] then
    begin
      vPath := Copy(vPath, 1, vInt - 1);
      Break;
    end;
  for vInt := Length(vPath) downto 1 do
    if vPath[vInt] = '/' then
    begin
      vPath := Copy(vPath, 1, vInt);
      Break;
    end;
  if (vPath = '') or (vPath[Length(vPath)] <> '/') then
    vPath := '/';
  Result := vOrigin + vPath + ALocation;
end;

{ TRALCookieJar }

constructor TRALCookieJar.Create;
begin
  inherited Create;
  FItems := TList.Create;
  FLock := TCriticalSection.Create;
  FMaxPerDomain := 50;
  FMaxTotal := 3000;
end;

destructor TRALCookieJar.Destroy;
begin
  Clear;
  FreeAndNil(FItems);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALCookieJar.Clear;
var
  vInt: IntegerRAL;
begin
  FLock.Acquire;
  try
    for vInt := 0 to FItems.Count - 1 do
      TObject(FItems[vInt]).Free;
    FItems.Clear;
  finally
    FLock.Release;
  end;
end;

procedure TRALCookieJar.ClearExpired;
begin
  FLock.Acquire;
  try
    DropExpired(NowUtc);
  finally
    FLock.Release;
  end;
end;

function TRALCookieJar.Count: IntegerRAL;
begin
  FLock.Acquire;
  try
    Result := FItems.Count;
  finally
    FLock.Release;
  end;
end;

function TRALCookieJar.CookieHeader(const AURL: StringRAL): StringRAL;
var
  vList: TStringList;
  vInt: IntegerRAL;
begin
  Result := '';
  vList := TStringList.Create;
  try
    Match(AURL, vList);
    for vInt := 0 to vList.Count - 1 do
    begin
      if Result <> '' then
        Result := Result + '; ';
      Result := Result + StringRAL(vList[vInt]);
    end;
  finally
    vList.Free;
  end;
end;

procedure TRALCookieJar.DropExpired(ANow: TDateTime);
var
  vInt: IntegerRAL;
  vEntry: TCookieEntry;
begin
  for vInt := FItems.Count - 1 downto 0 do
  begin
    vEntry := TCookieEntry(FItems[vInt]);
    if vEntry.Persistent and (vEntry.Info.Expires <= ANow) then
    begin
      vEntry.Free;
      FItems.Delete(vInt);
    end;
  end;
end;

procedure TRALCookieJar.EnforceLimits(const ADomain: StringRAL);
var
  vInt, vOldest, vInDomain: IntegerRAL;
  vEntry: TCookieEntry;

  function OldestOf(const ADom: StringRAL): IntegerRAL;
  var
    vI: IntegerRAL;
  begin
    Result := -1;
    for vI := 0 to FItems.Count - 1 do
      if ((ADom = '') or (TCookieEntry(FItems[vI]).Info.Domain = ADom)) and
         ((Result < 0) or (TCookieEntry(FItems[vI]).Sequence <
          TCookieEntry(FItems[Result]).Sequence)) then
        Result := vI;
  end;

begin
  if FMaxPerDomain > 0 then
    repeat
      vInDomain := 0;
      for vInt := 0 to FItems.Count - 1 do
        if TCookieEntry(FItems[vInt]).Info.Domain = ADomain then
          Inc(vInDomain);
      if vInDomain <= FMaxPerDomain then
        Break;
      vOldest := OldestOf(ADomain);
      vEntry := TCookieEntry(FItems[vOldest]);
      vEntry.Free;
      FItems.Delete(vOldest);
    until False;
  if FMaxTotal > 0 then
    while FItems.Count > FMaxTotal do
    begin
      vOldest := OldestOf('');
      vEntry := TCookieEntry(FItems[vOldest]);
      vEntry.Free;
      FItems.Delete(vOldest);
    end;
end;

function TRALCookieJar.IndexOfKey(const AName, ADomain, APath: StringRAL): IntegerRAL;
var
  vInt: IntegerRAL;
  vEntry: TCookieEntry;
begin
  Result := -1;
  for vInt := 0 to FItems.Count - 1 do
  begin
    vEntry := TCookieEntry(FItems[vInt]);
    if (vEntry.Info.Name = AName) and (vEntry.Info.Domain = ADomain) and
       (vEntry.Info.Path = APath) then
    begin
      Result := vInt;
      Exit;
    end;
  end;
end;

function TRALCookieJar.Info(AIndex: IntegerRAL; out AInfo: TRALCookieInfo): boolean;
begin
  FLock.Acquire;
  try
    Result := (AIndex >= 0) and (AIndex < FItems.Count);
    if Result then
      AInfo := TCookieEntry(FItems[AIndex]).Info;
  finally
    FLock.Release;
  end;
end;

procedure TRALCookieJar.Match(const AURL: StringRAL; ACookies: TStrings;
  ANow: TDateTime);
var
  vScheme, vHost, vPath: StringRAL;
  vInt, vJ: IntegerRAL;
  vEntry: TCookieEntry;
  vHits: TList;
  vSecure, vOk: boolean;
begin
  ACookies.Clear;
  if not SplitURL(AURL, vScheme, vHost, vPath) then
    Exit;
  if ANow = 0 then
    ANow := NowUtc;
  vSecure := SecureTransport(vScheme, vHost);
  vHits := TList.Create;
  try
    FLock.Acquire;
    try
      DropExpired(ANow);
      for vInt := 0 to FItems.Count - 1 do
      begin
        vEntry := TCookieEntry(FItems[vInt]);
        if vEntry.Info.Secure and (not vSecure) then
          Continue;
        if vEntry.Info.HostOnly then
          vOk := vEntry.Info.Domain = vHost
        else
          vOk := DomainMatches(vHost, vEntry.Info.Domain);
        if vOk and PathMatches(vPath, vEntry.Info.Path) then
        begin
          // longest path first, then the oldest: insertion into the sorted hits
          vJ := vHits.Count;
          while (vJ > 0) and
                ((Length(TCookieEntry(vHits[vJ - 1]).Info.Path) < Length(vEntry.Info.Path)) or
                 ((Length(TCookieEntry(vHits[vJ - 1]).Info.Path) = Length(vEntry.Info.Path)) and
                  (TCookieEntry(vHits[vJ - 1]).Sequence > vEntry.Sequence))) do
            Dec(vJ);
          vHits.Insert(vJ, vEntry);
        end;
      end;
      for vInt := 0 to vHits.Count - 1 do
      begin
        vEntry := TCookieEntry(vHits[vInt]);
        ACookies.Add(string(vEntry.Info.Name + '=' + vEntry.Info.Value));
      end;
    finally
      FLock.Release;
    end;
  finally
    vHits.Free;
  end;
end;

function TRALCookieJar.Store(const AURL, ASetCookie: StringRAL;
  ANow: TDateTime): boolean;
var
  vScheme, vHost, vPath: StringRAL;
  vParts: TStringList;
  vInt, vEq, vIdx: IntegerRAL;
  vText, vName, vValue, vAttr, vAVal: StringRAL;
  vAttrDomain, vAttrPath, vSameSite: StringRAL;
  vSecure, vHttpOnly, vHasMaxAge, vHasExpires, vExpired: boolean;
  vMaxAge: Int64RAL;
  vExpires, vDate: TDateTime;
  vEntry, vOld: TCookieEntry;
  vDomain: StringRAL;
  vHostOnly: boolean;

  function ParseMaxAge(const AText: StringRAL; out ASeconds: Int64RAL): boolean;
  var
    vI, vStart: IntegerRAL;
    vNeg: boolean;
  begin
    Result := False;
    ASeconds := 0;
    vNeg := (AText <> '') and (AText[1] = '-');
    vStart := 1;
    if vNeg then
      vStart := 2;
    if Length(AText) < vStart then
      Exit;
    for vI := vStart to Length(AText) do
    begin
      if not (AText[vI] in ['0'..'9']) then
        Exit;
      if ASeconds < cMaxAgeSeconds then
        ASeconds := ASeconds * 10 + Ord(AText[vI]) - Ord('0');
    end;
    if ASeconds > cMaxAgeSeconds then
      ASeconds := cMaxAgeSeconds;
    if vNeg then
      ASeconds := -ASeconds;
    Result := True;
  end;

begin
  Result := False;
  if not SplitURL(AURL, vScheme, vHost, vPath) then
    Exit;
  if ANow = 0 then
    ANow := NowUtc;

  vParts := TStringList.Create;
  try
    // split at ';'
    vEq := 1;
    for vInt := 1 to Length(ASetCookie) + 1 do
      if (vInt > Length(ASetCookie)) or (ASetCookie[vInt] = ';') then
      begin
        vParts.Add(string(Copy(ASetCookie, vEq, vInt - vEq)));
        vEq := vInt + 1;
      end;

    vText := StringRAL(vParts[0]);
    vEq := Pos('=', string(vText));
    if vEq < 1 then
      Exit;
    vName := RALTrim(Copy(vText, 1, vEq - 1));
    vValue := RALTrim(Copy(vText, vEq + 1, MaxInt));
    if (vName = '') or (Length(vName) + Length(vValue) > cMaxNameValue) then
      Exit;

    vAttrDomain := '';
    vAttrPath := '';
    vSameSite := '';
    vSecure := False;
    vHttpOnly := False;
    vHasMaxAge := False;
    vHasExpires := False;
    vMaxAge := 0;
    vExpires := 0;
    for vInt := 1 to vParts.Count - 1 do
    begin
      vText := RALTrim(StringRAL(vParts[vInt]));
      if vText = '' then
        Continue;
      vEq := Pos('=', string(vText));
      if vEq > 0 then
      begin
        vAttr := AsciiLower(RALTrim(Copy(vText, 1, vEq - 1)));
        vAVal := RALTrim(Copy(vText, vEq + 1, MaxInt));
      end
      else
      begin
        vAttr := AsciiLower(vText);
        vAVal := '';
      end;
      if Length(vAVal) > cMaxAttribute then
        Continue;
      if vAttr = 'expires' then
      begin
        if RALTryCookieDate(vAVal, vDate) then
        begin
          vHasExpires := True;
          vExpires := vDate;
        end;
      end
      else if vAttr = 'max-age' then
      begin
        if ParseMaxAge(vAVal, vMaxAge) then
          vHasMaxAge := True;
      end
      else if vAttr = 'domain' then
      begin
        if (vAVal <> '') and (vAVal[1] = '.') then
          Delete(vAVal, 1, 1);
        vAttrDomain := AsciiLower(vAVal);
      end
      else if vAttr = 'path' then
        vAttrPath := vAVal
      else if vAttr = 'secure' then
        vSecure := True
      else if vAttr = 'httponly' then
        vHttpOnly := True
      else if vAttr = 'samesite' then
        vSameSite := vAVal;
    end;
  finally
    vParts.Free;
  end;

  // the domain (5.3 steps 5 and 6)
  vDomain := vHost;
  vHostOnly := True;
  if vAttrDomain <> '' then
  begin
    if vAttrDomain = vHost then
      vHostOnly := (Pos('.', string(vHost)) = 0) or IsIPHost(vHost)
    else
    begin
      if (Pos('.', string(vAttrDomain)) = 0) or IsIPHost(vHost) or
         (not DomainMatches(vHost, vAttrDomain)) then
        Exit;
      vHostOnly := False;
    end;
    vDomain := vAttrDomain;
  end;

  if vSecure and (not SecureTransport(vScheme, vHost)) then
    Exit;

  if (vAttrPath = '') or (vAttrPath[1] <> '/') then
    vAttrPath := DefaultPath(vPath);

  // Max-Age wins over Expires (5.3 step 3)
  vExpired := False;
  if vHasMaxAge then
  begin
    vHasExpires := True;
    if vMaxAge <= 0 then
      vExpired := True
    else
      vExpires := ANow + vMaxAge / 86400;
  end
  else if vHasExpires then
    vExpired := vExpires <= ANow;

  FLock.Acquire;
  try
    vIdx := IndexOfKey(vName, vDomain, vAttrPath);
    if vExpired then
    begin
      if vIdx >= 0 then
      begin
        TCookieEntry(FItems[vIdx]).Free;
        FItems.Delete(vIdx);
      end;
      Result := True;
      Exit;
    end;
    vEntry := TCookieEntry.Create;
    vEntry.Info.Name := vName;
    vEntry.Info.Value := vValue;
    vEntry.Info.Domain := vDomain;
    vEntry.Info.Path := vAttrPath;
    if vHasExpires then
      vEntry.Info.Expires := vExpires
    else
      vEntry.Info.Expires := 0;
    vEntry.Info.Secure := vSecure;
    vEntry.Info.HttpOnly := vHttpOnly;
    vEntry.Info.HostOnly := vHostOnly;
    vEntry.Info.SameSite := vSameSite;
    vEntry.Persistent := vHasExpires;
    Inc(FSequence);
    vEntry.Sequence := FSequence;
    if vIdx >= 0 then
    begin
      // a replaced cookie keeps its place in the arrival order (5.3 step 11)
      vOld := TCookieEntry(FItems[vIdx]);
      vEntry.Sequence := vOld.Sequence;
      vOld.Free;
      FItems[vIdx] := vEntry;
    end
    else
      FItems.Add(vEntry);
    EnforceLimits(vDomain);
    Result := True;
  finally
    FLock.Release;
  end;
end;

procedure TRALCookieJar.StoreLines(const AURL: StringRAL; ALines: TStrings;
  ANow: TDateTime);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to ALines.Count - 1 do
    Store(AURL, StringRAL(ALines[vInt]), ANow);
end;

end.
