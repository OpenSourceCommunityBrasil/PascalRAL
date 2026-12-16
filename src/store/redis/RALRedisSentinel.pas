{ Redis Sentinel: TRALRedisSentinel keeps the addresses of the Sentinels and the name of the
  group, finds the master and the healthy replicas, and (Active) listens to the Sentinel's
  events on one connection of its own. TRALRedisClient (and through it the subscriber, the
  store and the hub backplane) only asks it where the master is: everything that speaks to a
  Sentinel is here. }
unit RALRedisSentinel;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALExceptions, RALCustomObjects, RALClient, RALSocket, RALTLS,
  RALRedisClient;

const
  /// The port of a Sentinel when its line in Sentinels has none.
  RALRedisSentinelDefaultPort = 26379;

type
  { The kinds of Sentinel event TRALRedisSentinel understands; the others are sekOther
    (they still reach OnEvent) }
  TRALRedisSentinelEventKind = (sekOther, sekSwitchMaster, sekSDown, sekODown, sekSUp,
    sekOUp, sekSlaveAdded, sekSentinelAdded, sekFailoverEnd, sekReboot);

  /// What an instance a Sentinel talks about is.
  TRALRedisInstanceKind = (rikMaster, rikSlave, rikSentinel);

  { A Sentinel event, parsed. Host and Port are the instance (for sekSwitchMaster the new
    master, OldHost and OldPort the old one); MasterName, MasterHost and MasterPort are the
    master the instance belongs to (the part after the @) }
  TRALRedisSentinelEvent = record
    /// The event channel as the Sentinel wrote it (+sdown, +switch-master...).
    Channel: StringRAL;
    /// What the event is.
    Kind: TRALRedisSentinelEventKind;
    /// Master, replica or Sentinel (for the instance events).
    InstanceKind: TRALRedisInstanceKind;
    /// Name of the instance (the group name for the master, host:port for the others).
    Name: StringRAL;
    /// Host of the instance.
    Host: StringRAL;
    /// Port of the instance.
    Port: IntegerRAL;
    /// Group the instance belongs to; the group itself for a master.
    MasterName: StringRAL;
    /// Host of the master of the instance.
    MasterHost: StringRAL;
    /// Port of the master of the instance.
    MasterPort: IntegerRAL;
    /// The old master of a sekSwitchMaster.
    OldHost: StringRAL;
    /// The port of the old master of a sekSwitchMaster.
    OldPort: IntegerRAL;
  end;

  /// What a TRALRedisSentinel counted (a copy).
  TRALRedisSentinelStats = record
    /// Times the master changed address.
    MasterSwitches: Int64RAL;
    /// +sdown events of the group (an instance the Sentinel thinks is down).
    SDownEvents: Int64RAL;
    /// +odown events of the group (a master most Sentinels think is down).
    ODownEvents: Int64RAL;
    /// Times the Sentinel that answered was not the one before.
    SentinelRotations: Int64RAL;
    /// Questions about the master that went to the network.
    ResolveCalls: Int64RAL;
    /// Of them, those that no Sentinel could answer.
    ResolveFailures: Int64RAL;
    /// Times a client said the address failed (Invalidate).
    Invalidations: Int64RAL;
    /// Connections of the event thread made after the first.
    EventReconnects: Int64RAL;
    /// When the master last changed (0: never).
    LastSwitchAt: TDateTime;
    { Milliseconds between the master being given up and a new one found, the last time
      (0: never happened) }
    LastFailoverMs: Int64RAL;
    /// The master now, host:port ('' before the first answer).
    CurrentMaster: StringRAL;
    /// The Sentinel that answered last, host:port.
    CurrentSentinel: StringRAL;
    /// Healthy replicas in the last answer.
    ReplicaCount: IntegerRAL;
    /// The event connection is up and subscribed.
    EventsConnected: boolean;
  end;

  /// The master moved from the old address to the new one (+switch-master).
  TRALRedisMasterSwitchEvent = procedure(Sender: TObject; const AOldHost: StringRAL;
    AOldPort: IntegerRAL; const ANewHost: StringRAL; ANewPort: IntegerRAL) of object;
  /// A master, replica or Sentinel of the group went down (+sdown, +odown) or came back (-sdown, -odown).
  TRALRedisInstanceEventNotify = procedure(Sender: TObject;
    const AEvent: TRALRedisSentinelEvent) of object;
  /// Any event of the Sentinel, as it came.
  TRALRedisSentinelRawEvent = procedure(Sender: TObject; const AChannel,
    APayload: StringRAL) of object;
  /// The event connection or a question failed with AMessage.
  TRALRedisSentinelErrorEvent = procedure(Sender: TObject; const AMessage: StringRAL) of object;

  TRALRedisSentinel = class;

  /// The thread of the event connection of a TRALRedisSentinel.
  TRALRedisSentinelThread = class(TThread)
  private
    FOwner: TRALRedisSentinel;
  protected
    procedure Execute; override;
  public
    /// A thread for AOwner, started at once.
    constructor Create(AOwner: TRALRedisSentinel);
  end;

  { The Sentinels of a group: finds the master by name (SENTINEL get-master-addr-by-name)
    and the healthy replicas (SENTINEL replicas), asking the listed Sentinels in turn, and,
    Active, follows their events (+switch-master, +sdown, -sdown, +odown, -odown) on one
    connection, so the master is known to have moved before a command fails. A
    TRALRedisClient whose Sentinel property points here connects to what this says. The
    login of the Sentinels (UserName, Password, SSL) is not the login of the data nodes,
    which stay in the client }
  TRALRedisSentinel = class(TRALRedisTopology)
  private
    FActive: boolean;
    FCacheValid: boolean;
    FCommandTimeout: IntegerRAL;
    FConnectTimeout: IntegerRAL;
    FConnector: TRALRedisConnector;
    FDiscoverSentinels: boolean;
    /// Sentinels the group told about (memory only, never written to Sentinels).
    FDiscovered: TStringList;
    /// Index the event thread picks the next Sentinel from.
    FEventIndex: IntegerRAL;
    FEventsConnected: boolean;
    FEventsEverConnected: boolean;
    FGeneration: IntegerRAL;
    /// When the cache was given up (RALSocketNow), 0 while it is valid.
    FInvalidatedAt: Int64RAL;
    /// The Sentinel that answered last (host:port): the next round starts there.
    FLastGood: string;
    /// Guards the cache, the lists and the stats.
    FLock: TCriticalSection;
    FMasterHost: StringRAL;
    FMasterName: StringRAL;
    FMasterPort: IntegerRAL;
    /// The master was known once (a change after that is a switch).
    FMasterKnown: boolean;
    FOnError: TRALRedisSentinelErrorEvent;
    FOnEvent: TRALRedisSentinelRawEvent;
    FOnInstanceDown: TRALRedisInstanceEventNotify;
    FOnInstanceUp: TRALRedisInstanceEventNotify;
    FOnMasterSwitch: TRALRedisMasterSwitchEvent;
    FOnValidateServerCert: TRALOnValidateCert;
    FPassword: StringRAL;
    FProtocol: TRALRedisProtocol;
    FReconnectInterval: IntegerRAL;
    FReplicaCache: TStringList;
    FReplicaRefreshInterval: IntegerRAL;
    /// The replica cache is old (an event said something changed).
    FReplicasDirty: boolean;
    FReplicaStamp: Int64RAL;
    /// One question about the master at a time.
    FResolveLock: TCriticalSection;
    FSentinels: TStrings;
    FSSL: TRALRedisSSL;
    FStats: TRALRedisSentinelStats;
    FSynchronizeEvents: boolean;
    FSyncEvent: TRALRedisSentinelEvent;
    FSyncPayload: StringRAL;
    FSyncText: StringRAL;
    FSyncWhat: IntegerRAL;
    FThread: TRALRedisSentinelThread;
    FUserName: StringRAL;

    procedure DiscoverMore;
    procedure Fire(AWhat: IntegerRAL);
    procedure HandleEvent(const AChannel, APayload: StringRAL);
    function NewSentinelConnection(const AAddress: string): TRALRedisConnection;
    function Order: TStringList;
    procedure RefreshReplicas;
    procedure RunEvents(AThread: TRALRedisSentinelThread);
    procedure SetActive(AValue: boolean);
    procedure SetMaster(const AHost: StringRAL; APort: IntegerRAL);
    procedure SetSentinels(AValue: TStrings);
    procedure SetSSL(AValue: TRALRedisSSL);
    procedure SyncDispatch;
    function SentinelCall(const AArgs: array of RawByteString; ASkipNil: boolean): TRALRedisReply;
    function GetStats: TRALRedisSentinelStats;
  protected
    function GetGeneration: IntegerRAL; override;
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { Adds the counters of Stats as Prometheus lines to AOutput, ready for the OnCollect of a
      TRALMetricsPlugin (ral_redis_sentinel_master_switches_total, ..._sdown_total,
      ..._odown_total, ..._failover_seconds, ..._replicas) }
    procedure AddMetrics(AOutput: TStrings);
    { SENTINEL FAILOVER: asks the Sentinels to promote a replica now, without the master
      being down (a clean switch) }
    procedure Failover;
    { SENTINEL master: what the Sentinel knows of the master (name=value lines) into AText }
    procedure Info(AText: TStrings);
    procedure Invalidate; override;
    function MasterAddress(out AHost: StringRAL; out APort: IntegerRAL): boolean; override;
    { PING to the Sentinel at AHost:APort (the login and TLS of this component); False when it
      does not answer }
    function Ping(const AHost: StringRAL; APort: IntegerRAL): boolean;
    function Replicas(AList: TStrings): IntegerRAL; override;

    /// What the component counted (a copy).
    property Stats: TRALRedisSentinelStats read GetStats;
  published
    { Follow the events of the Sentinels on one connection of its own (a thread). Off, the
      component answers on demand and there are no events }
    property Active: boolean read FActive write SetActive default False;
    /// Milliseconds a Sentinel may take to answer a command.
    property CommandTimeout: IntegerRAL read FCommandTimeout write FCommandTimeout default 3000;
    /// Milliseconds a connection to a Sentinel may take.
    property ConnectTimeout: IntegerRAL read FConnectTimeout write FConnectTimeout default 2000;
    { Add to the list, in memory, the Sentinels the group knows (SENTINEL sentinels); the
      list of Sentinels is never rewritten }
    property DiscoverSentinels: boolean read FDiscoverSentinels write FDiscoverSentinels
      default True;
    /// The group (the name of "sentinel monitor <name> ..."); required.
    property MasterName: StringRAL read FMasterName write FMasterName;
    /// The connection to the Sentinels failed or broke (it is made again, on another Sentinel).
    property OnError: TRALRedisSentinelErrorEvent read FOnError write FOnError;
    /// Every event of the Sentinel, as it came (Active only).
    property OnEvent: TRALRedisSentinelRawEvent read FOnEvent write FOnEvent;
    /// -sdown or -odown of an instance of the group.
    property OnInstanceUp: TRALRedisInstanceEventNotify read FOnInstanceUp write FOnInstanceUp;
    /// +sdown or +odown of an instance of the group.
    property OnInstanceDown: TRALRedisInstanceEventNotify read FOnInstanceDown write FOnInstanceDown;
    /// +switch-master of the group.
    property OnMasterSwitch: TRALRedisMasterSwitchEvent read FOnMasterSwitch write FOnMasterSwitch;
    /// Decides whether the certificate of a Sentinel is accepted (TLS); it overrides pins.
    property OnValidateServerCert: TRALOnValidateCert read FOnValidateServerCert
      write FOnValidateServerCert;
    /// Password of the Sentinels (requirepass of the Sentinel, or of UserName).
    property Password: StringRAL read FPassword write FPassword;
    /// RESP version asked of the Sentinels (rp3 falls back to rp2).
    property Protocol: TRALRedisProtocol read FProtocol write FProtocol default rp3;
    /// Milliseconds between the attempts to reconnect the event connection.
    property ReconnectInterval: IntegerRAL read FReconnectInterval write FReconnectInterval
      default 1000;
    { Milliseconds after which the list of replicas is asked again (events ask it sooner) }
    property ReplicaRefreshInterval: IntegerRAL read FReplicaRefreshInterval
      write FReplicaRefreshInterval default 30000;
    { One Sentinel per line, host:port (the port is 26379 when missing; IPv6 as [::1]:26379).
      They are asked in turn, starting with the last one that answered }
    property Sentinels: TStrings read FSentinels write SetSentinels;
    /// TLS to the Sentinels (the data nodes' TLS is the client's).
    property SSL: TRALRedisSSL read FSSL write SetSSL;
    { Fire the events on the main thread (TThread.Synchronize); False (the default) fires them
      on the thread of the component }
    property SynchronizeEvents: boolean read FSynchronizeEvents write FSynchronizeEvents
      default False;
    /// User of the Sentinels' ACL; empty is the default user.
    property UserName: StringRAL read FUserName write FUserName;
  end;

{ Host:port as a Sentinel list line (an IPv6 host gets its brackets) }
function RALRedisFormatAddress(const AHost: StringRAL; APort: IntegerRAL): string;
{ The answer of SENTINEL get-master-addr-by-name (two texts: host and port); False for a null
  answer (the Sentinel does not know the group) or an invalid one }
function RALRedisParseMasterAddr(AReply: TRALRedisReply; out AHost: StringRAL;
  out APort: IntegerRAL): boolean;
{ The answer of SENTINEL replicas (RESP2 flat arrays or RESP3 maps): adds the host:port of
  every healthy replica to AList and returns how many. Left out: s_down, o_down,
  disconnected, a master flag, slave-priority 0 and a link to the master down for more than
  AMaxLinkDownMs milliseconds (0: any time) }
function RALRedisParseReplicas(AReply: TRALRedisReply; AList: TStrings;
  AMaxLinkDownMs: Int64RAL = 30000): IntegerRAL;
{ Parses an event the Sentinel published on AChannel; False when the payload is not what the
  channel promises (the thread goes on). Channels it does not know are sekOther, True }
function RALRedisParseSentinelEvent(const AChannel, APayload: StringRAL;
  out AEvent: TRALRedisSentinelEvent): boolean;

implementation

const
  /// What FSyncWhat says is to be fired.
  cWhatSwitch = 1;
  cWhatDown = 2;
  cWhatUp = 3;
  cWhatEvent = 4;
  cWhatError = 5;

{ Splits AText at blanks into AParts. }
procedure SplitBlanks(const AText: string; AParts: TStrings);
var
  vInt, vStart: IntegerRAL;
begin
  AParts.Clear;
  vStart := 0;
  for vInt := 1 to Length(AText) + 1 do
    if (vInt > Length(AText)) or (AText[vInt] = ' ') then
    begin
      if vStart > 0 then
      begin
        AParts.Add(Copy(AText, vStart, vInt - vStart));
        vStart := 0;
      end;
    end
    else if vStart = 0 then
      vStart := vInt;
end;

function RALRedisFormatAddress(const AHost: StringRAL; APort: IntegerRAL): string;
begin
  if Pos(':', string(AHost)) > 0 then
    Result := '[' + string(AHost) + ']:' + IntToStr(APort)
  else
    Result := string(AHost) + ':' + IntToStr(APort);
end;

function RALRedisParseMasterAddr(AReply: TRALRedisReply; out AHost: StringRAL;
  out APort: IntegerRAL): boolean;
begin
  Result := False;
  AHost := '';
  APort := 0;
  if (AReply = nil) or AReply.IsNil or (AReply.Kind <> rrkArray) or (AReply.Count < 2) then
    Exit;
  AHost := AReply[0].AsString;
  APort := StrToIntDef(string(AReply[1].AsString), 0);
  Result := (AHost <> '') and (APort >= 1) and (APort <= 65535);
end;

function RALRedisParseReplicas(AReply: TRALRedisReply; AList: TStrings;
  AMaxLinkDownMs: Int64RAL): IntegerRAL;
var
  vInt: IntegerRAL;
  vItem, vField: TRALRedisReply;
  vFlags, vIP: string;
  vPort: IntegerRAL;
  vDown: Int64RAL;
  vFlagList: TStringList;
begin
  Result := 0;
  if (AReply = nil) or (AReply.Kind <> rrkArray) then
    Exit;
  vFlagList := TStringList.Create;
  try
    vFlagList.Delimiter := ',';
    vFlagList.StrictDelimiter := True;
    for vInt := 0 to AReply.Count - 1 do
    begin
      vItem := AReply[vInt];
      vField := vItem.Find('ip');
      if vField = nil then
        Continue;
      vIP := string(vField.AsString);
      vField := vItem.Find('port');
      if vField = nil then
        Continue;
      vPort := StrToIntDef(string(vField.AsString), 0);
      if (vIP = '') or (vPort < 1) then
        Continue;
      vFlags := '';
      vField := vItem.Find('flags');
      if vField <> nil then
        vFlags := string(vField.AsString);
      vFlagList.DelimitedText := vFlags;
      if (vFlagList.IndexOf('s_down') >= 0) or (vFlagList.IndexOf('o_down') >= 0) or
         (vFlagList.IndexOf('disconnected') >= 0) or (vFlagList.IndexOf('master') >= 0) then
        Continue;
      vField := vItem.Find('slave-priority');
      if (vField <> nil) and (vField.AsString = '0') then
        Continue;
      vField := vItem.Find('master-link-down-time');
      if (vField <> nil) and (AMaxLinkDownMs > 0) then
      begin
        vDown := StrToInt64Def(string(vField.AsString), 0);
        if vDown > AMaxLinkDownMs then
          Continue;
      end;
      AList.Add(RALRedisFormatAddress(StringRAL(vIP), vPort));
      Inc(Result);
    end;
  finally
    vFlagList.Free;
  end;
end;

function RALRedisParseSentinelEvent(const AChannel, APayload: StringRAL;
  out AEvent: TRALRedisSentinelEvent): boolean;
var
  vParts: TStringList;
  vAt: IntegerRAL;
  vChannel: string;
begin
  AEvent.Channel := AChannel;
  AEvent.Name := '';
  AEvent.Host := '';
  AEvent.Port := 0;
  AEvent.MasterName := '';
  AEvent.MasterHost := '';
  AEvent.MasterPort := 0;
  AEvent.OldHost := '';
  AEvent.OldPort := 0;
  AEvent.InstanceKind := rikMaster;
  AEvent.Kind := sekOther;
  Result := True;
  vChannel := string(AChannel);
  vParts := TStringList.Create;
  try
    SplitBlanks(string(APayload), vParts);
    if vChannel = '+switch-master' then
    begin
      // <master name> <old ip> <old port> <new ip> <new port>
      if vParts.Count < 5 then
      begin
        Result := False;
        Exit;
      end;
      AEvent.Kind := sekSwitchMaster;
      AEvent.InstanceKind := rikMaster;
      AEvent.MasterName := StringRAL(vParts[0]);
      AEvent.Name := AEvent.MasterName;
      AEvent.OldHost := StringRAL(vParts[1]);
      AEvent.OldPort := StrToIntDef(vParts[2], 0);
      AEvent.Host := StringRAL(vParts[3]);
      AEvent.Port := StrToIntDef(vParts[4], 0);
      AEvent.MasterHost := AEvent.Host;
      AEvent.MasterPort := AEvent.Port;
      Result := (AEvent.Port > 0) and (AEvent.OldPort > 0);
      Exit;
    end;
    if (vChannel = '+sdown') or (vChannel = '-sdown') or (vChannel = '+odown') or
       (vChannel = '-odown') or (vChannel = '+slave') or (vChannel = '+sentinel') or
       (vChannel = '+reboot') then
    begin
      // <type> <name> <ip> <port> [@ <master name> <ip> <port>] [#quorum ...]
      if vParts.Count < 4 then
      begin
        Result := False;
        Exit;
      end;
      if vParts[0] = 'master' then
        AEvent.InstanceKind := rikMaster
      else if (vParts[0] = 'slave') or (vParts[0] = 'replica') then
        AEvent.InstanceKind := rikSlave
      else if vParts[0] = 'sentinel' then
        AEvent.InstanceKind := rikSentinel
      else
      begin
        Result := False;
        Exit;
      end;
      AEvent.Name := StringRAL(vParts[1]);
      AEvent.Host := StringRAL(vParts[2]);
      AEvent.Port := StrToIntDef(vParts[3], 0);
      if AEvent.Port < 1 then
      begin
        Result := False;
        Exit;
      end;
      vAt := vParts.IndexOf('@');
      if (vAt >= 0) and (vAt + 3 < vParts.Count) then
      begin
        AEvent.MasterName := StringRAL(vParts[vAt + 1]);
        AEvent.MasterHost := StringRAL(vParts[vAt + 2]);
        AEvent.MasterPort := StrToIntDef(vParts[vAt + 3], 0);
      end
      else if AEvent.InstanceKind = rikMaster then
      begin
        AEvent.MasterName := AEvent.Name;
        AEvent.MasterHost := AEvent.Host;
        AEvent.MasterPort := AEvent.Port;
      end;
      if vChannel = '+sdown' then
        AEvent.Kind := sekSDown
      else if vChannel = '-sdown' then
        AEvent.Kind := sekSUp
      else if vChannel = '+odown' then
        AEvent.Kind := sekODown
      else if vChannel = '-odown' then
        AEvent.Kind := sekOUp
      else if vChannel = '+slave' then
        AEvent.Kind := sekSlaveAdded
      else if vChannel = '+sentinel' then
        AEvent.Kind := sekSentinelAdded
      else
        AEvent.Kind := sekReboot;
      Exit;
    end;
    if vChannel = '+failover-end' then
    begin
      // master <name> <ip> <port>
      AEvent.Kind := sekFailoverEnd;
      if (vParts.Count >= 4) and (vParts[0] = 'master') then
      begin
        AEvent.InstanceKind := rikMaster;
        AEvent.Name := StringRAL(vParts[1]);
        AEvent.MasterName := AEvent.Name;
        AEvent.Host := StringRAL(vParts[2]);
        AEvent.Port := StrToIntDef(vParts[3], 0);
        AEvent.MasterHost := AEvent.Host;
        AEvent.MasterPort := AEvent.Port;
      end;
      Exit;
    end;
  finally
    vParts.Free;
  end;
end;

{ TRALRedisSentinelThread }

constructor TRALRedisSentinelThread.Create(AOwner: TRALRedisSentinel);
begin
  FOwner := AOwner;
  inherited Create(False);
end;

procedure TRALRedisSentinelThread.Execute;
begin
  FOwner.RunEvents(Self);
end;

{ TRALRedisSentinel }

constructor TRALRedisSentinel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLock := TCriticalSection.Create;
  FResolveLock := TCriticalSection.Create;
  FSSL := TRALRedisSSL.Create;
  FConnector := TRALRedisConnector.Create(FSSL);
  FSentinels := TStringList.Create;
  FDiscovered := TStringList.Create;
  FReplicaCache := TStringList.Create;
  FProtocol := rp3;
  FConnectTimeout := 2000;
  FCommandTimeout := 3000;
  FReconnectInterval := 1000;
  FReplicaRefreshInterval := 30000;
  FDiscoverSentinels := True;
end;

destructor TRALRedisSentinel.Destroy;
begin
  SetActive(False);
  FreeAndNil(FReplicaCache);
  FreeAndNil(FDiscovered);
  FreeAndNil(FSentinels);
  FreeAndNil(FConnector);
  FreeAndNil(FSSL);
  FreeAndNil(FResolveLock);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALRedisSentinel.AddMetrics(AOutput: TStrings);
var
  vStats: TRALRedisSentinelStats;
  vLabel: string;
begin
  vStats := Stats;
  vLabel := '{group="' + string(FMasterName) + '"}';
  AOutput.Add('# TYPE ral_redis_sentinel_master_switches_total counter');
  AOutput.Add('ral_redis_sentinel_master_switches_total' + vLabel + ' ' + IntToStr(vStats.MasterSwitches));
  AOutput.Add('# TYPE ral_redis_sentinel_sdown_total counter');
  AOutput.Add('ral_redis_sentinel_sdown_total' + vLabel + ' ' + IntToStr(vStats.SDownEvents));
  AOutput.Add('# TYPE ral_redis_sentinel_odown_total counter');
  AOutput.Add('ral_redis_sentinel_odown_total' + vLabel + ' ' + IntToStr(vStats.ODownEvents));
  AOutput.Add('# TYPE ral_redis_sentinel_resolve_failures_total counter');
  AOutput.Add('ral_redis_sentinel_resolve_failures_total' + vLabel + ' ' + IntToStr(vStats.ResolveFailures));
  AOutput.Add('# TYPE ral_redis_sentinel_last_failover_seconds gauge');
  AOutput.Add('ral_redis_sentinel_last_failover_seconds' + vLabel + ' ' +
    IntToStr(vStats.LastFailoverMs div 1000) + '.' + Format('%.3d', [vStats.LastFailoverMs mod 1000]));
  AOutput.Add('# TYPE ral_redis_sentinel_replicas gauge');
  AOutput.Add('ral_redis_sentinel_replicas' + vLabel + ' ' + IntToStr(vStats.ReplicaCount));
end;

procedure TRALRedisSentinel.DiscoverMore;
var
  vReply: TRALRedisReply;
  vInt: IntegerRAL;
  vIP: TRALRedisReply;
  vPort: TRALRedisReply;
  vAddress: string;
begin
  if not FDiscoverSentinels then
    Exit;
  try
    vReply := SentinelCall(['SENTINEL', 'sentinels', RawByteString(FMasterName)], False);
  except
    on E: ERALRedisErrorAuth do
      raise;
    on E: ERALRedisError do
      Exit; // nothing to learn; the list we have keeps working
  end;
  try
    FLock.Acquire;
    try
      for vInt := 0 to vReply.Count - 1 do
      begin
        vIP := vReply[vInt].Find('ip');
        vPort := vReply[vInt].Find('port');
        if (vIP = nil) or (vPort = nil) then
          Continue;
        vAddress := RALRedisFormatAddress(vIP.AsString, StrToIntDef(string(vPort.AsString), 0));
        if (FDiscovered.IndexOf(vAddress) < 0) and (FSentinels.IndexOf(vAddress) < 0) then
          FDiscovered.Add(vAddress);
      end;
    finally
      FLock.Release;
    end;
  finally
    vReply.Free;
  end;
end;

procedure TRALRedisSentinel.Failover;
begin
  if FMasterName = '' then
    raise ERALRedisError.Create(emRedisSentinelNoMasterName);
  SentinelCall(['SENTINEL', 'FAILOVER', RawByteString(FMasterName)], False).Free;
end;

procedure TRALRedisSentinel.Fire(AWhat: IntegerRAL);
begin
  if FSynchronizeEvents and (FThread <> nil) then
  begin
    FSyncWhat := AWhat;
    TThread.Synchronize(FThread, {$IFDEF FPC}@{$ENDIF}SyncDispatch);
  end
  else
  begin
    FSyncWhat := AWhat;
    SyncDispatch;
  end;
end;

function TRALRedisSentinel.GetGeneration: IntegerRAL;
begin
  Result := FGeneration;
end;

function TRALRedisSentinel.GetStats: TRALRedisSentinelStats;
begin
  FLock.Acquire;
  try
    Result := FStats;
    if FMasterKnown then
      Result.CurrentMaster := StringRAL(RALRedisFormatAddress(FMasterHost, FMasterPort))
    else
      Result.CurrentMaster := '';
    Result.CurrentSentinel := StringRAL(FLastGood);
    Result.ReplicaCount := FReplicaCache.Count;
    Result.EventsConnected := FEventsConnected;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisSentinel.HandleEvent(const AChannel, APayload: StringRAL);
var
  vEvent: TRALRedisSentinelEvent;
  vParsed, vOurs: boolean;
begin
  FSyncText := AChannel;
  FSyncPayload := APayload;
  Fire(cWhatEvent);
  try
    vParsed := RALRedisParseSentinelEvent(AChannel, APayload, vEvent);
  except
    vParsed := False; // a payload that does not parse never stops the thread
  end;
  if (not vParsed) or (vEvent.Kind = sekOther) then
    Exit;
  vOurs := (vEvent.MasterName = FMasterName) or
    ((vEvent.InstanceKind = rikMaster) and (vEvent.Name = FMasterName));
  if not vOurs then
    Exit;
  case vEvent.Kind of
    sekSwitchMaster:
      begin
        SetMaster(vEvent.Host, vEvent.Port);
        FLock.Acquire;
        try
          FReplicasDirty := True;
        finally
          FLock.Release;
        end;
        FSyncEvent := vEvent;
        Fire(cWhatSwitch);
      end;
    sekSDown, sekODown:
      begin
        FLock.Acquire;
        try
          if vEvent.Kind = sekSDown then
            Inc(FStats.SDownEvents)
          else
            Inc(FStats.ODownEvents);
          FReplicasDirty := True;
        finally
          FLock.Release;
        end;
        FSyncEvent := vEvent;
        Fire(cWhatDown);
      end;
    sekSUp, sekOUp:
      begin
        FLock.Acquire;
        try
          FReplicasDirty := True;
        finally
          FLock.Release;
        end;
        FSyncEvent := vEvent;
        Fire(cWhatUp);
      end;
    sekSlaveAdded, sekFailoverEnd, sekReboot:
      begin
        FLock.Acquire;
        try
          FReplicasDirty := True;
        finally
          FLock.Release;
        end;
      end;
  end;
end;

procedure TRALRedisSentinel.Info(AText: TStrings);
var
  vReply: TRALRedisReply;
  vInt: IntegerRAL;
begin
  if FMasterName = '' then
    raise ERALRedisError.Create(emRedisSentinelNoMasterName);
  vReply := SentinelCall(['SENTINEL', 'master', RawByteString(FMasterName)], False);
  try
    vInt := 0;
    while vInt + 1 < vReply.Count do
    begin
      AText.Add(string(vReply[vInt].AsString) + '=' + string(vReply[vInt + 1].AsString));
      Inc(vInt, 2);
    end;
  finally
    vReply.Free;
  end;
end;

procedure TRALRedisSentinel.Invalidate;
begin
  FLock.Acquire;
  try
    Inc(FStats.Invalidations);
    if FCacheValid then
    begin
      FCacheValid := False;
      if FInvalidatedAt = 0 then
        FInvalidatedAt := RALSocketNow;
    end;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisSentinel.Loaded;
begin
  inherited Loaded;
  if FActive then
  begin
    FActive := False;
    SetActive(True);
  end;
end;

function TRALRedisSentinel.MasterAddress(out AHost: StringRAL; out APort: IntegerRAL): boolean;
var
  vReply: TRALRedisReply;
  vHost: StringRAL;
  vPort: IntegerRAL;
begin
  Result := True;
  if FMasterName = '' then
    raise ERALRedisError.Create(emRedisSentinelNoMasterName);
  FLock.Acquire;
  try
    if FCacheValid then
    begin
      AHost := FMasterHost;
      APort := FMasterPort;
      Exit;
    end;
  finally
    FLock.Release;
  end;
  // one question at a time: the others wait for its answer instead of asking the same again
  FResolveLock.Acquire;
  try
    FLock.Acquire;
    try
      if FCacheValid then
      begin
        AHost := FMasterHost;
        APort := FMasterPort;
        Exit;
      end;
      Inc(FStats.ResolveCalls);
    finally
      FLock.Release;
    end;
    try
      vReply := SentinelCall(['SENTINEL', 'get-master-addr-by-name', RawByteString(FMasterName)],
        True);
    except
      FLock.Acquire;
      try
        Inc(FStats.ResolveFailures);
      finally
        FLock.Release;
      end;
      raise;
    end;
    try
      if not RALRedisParseMasterAddr(vReply, vHost, vPort) then
        raise ERALRedisError.CreateFmt(emRedisSentinelAnswer, [string(vReply.AsString)]);
    finally
      vReply.Free;
    end;
    SetMaster(vHost, vPort);
    AHost := vHost;
    APort := vPort;
    DiscoverMore;
  finally
    FResolveLock.Release;
  end;
end;

function TRALRedisSentinel.NewSentinelConnection(const AAddress: string): TRALRedisConnection;
var
  vSettings: TRALRedisSettings;
  vHost: StringRAL;
  vPort: IntegerRAL;
begin
  if not RALRedisSplitAddress(AAddress, RALRedisSentinelDefaultPort, vHost, vPort) then
    raise ERALRedisError.CreateFmt(emRedisSentinelBadAddress, [AAddress]);
  FillChar(vSettings, SizeOf(vSettings), 0);
  vSettings.Host := vHost;
  vSettings.Port := vPort;
  vSettings.UserName := FUserName;
  vSettings.Password := FPassword;
  vSettings.Protocol := FProtocol;
  vSettings.ClientName := 'ral-sentinel';
  vSettings.ConnectTimeout := FConnectTimeout;
  vSettings.CommandTimeout := FCommandTimeout;
  vSettings.Database := 0; // a Sentinel has no SELECT
  Result := FConnector.Connect(vSettings, Self, FOnValidateServerCert);
end;

function TRALRedisSentinel.Order: TStringList;
var
  vInt, vPos: IntegerRAL;
  vHost: StringRAL;
  vPort: IntegerRAL;
  vAddress: string;
begin
  Result := TStringList.Create;
  FLock.Acquire;
  try
    for vInt := 0 to FSentinels.Count + FDiscovered.Count - 1 do
    begin
      if vInt < FSentinels.Count then
        vAddress := Trim(FSentinels[vInt])
      else
        vAddress := FDiscovered[vInt - FSentinels.Count];
      if vAddress = '' then
        Continue;
      if RALRedisSplitAddress(vAddress, RALRedisSentinelDefaultPort, vHost, vPort) then
        vAddress := RALRedisFormatAddress(vHost, vPort);
      if Result.IndexOf(vAddress) < 0 then
        Result.Add(vAddress);
    end;
    // the last one that answered goes first
    vPos := Result.IndexOf(FLastGood);
    if vPos > 0 then
    begin
      Result.Delete(vPos);
      Result.Insert(0, FLastGood);
    end;
  finally
    FLock.Release;
  end;
end;

function TRALRedisSentinel.Ping(const AHost: StringRAL; APort: IntegerRAL): boolean;
var
  vConn: TRALRedisConnection;
  vReply: TRALRedisReply;
begin
  Result := False;
  try
    vConn := NewSentinelConnection(RALRedisFormatAddress(AHost, APort));
  except
    on E: ERALRedisErrorAuth do
      raise;
    on E: ERALRedisError do
      Exit;
  end;
  try
    try
      vReply := vConn.Execute(['PING']);
      try
        Result := (vReply.Kind <> rrkError) and (UpperCase(string(vReply.AsString)) = 'PONG');
      finally
        vReply.Free;
      end;
    except
      on E: ERALRedisError do
        Result := False;
    end;
  finally
    vConn.Free;
  end;
end;

procedure TRALRedisSentinel.RefreshReplicas;
var
  vReply: TRALRedisReply;
  vList: TStringList;
begin
  vReply := SentinelCall(['SENTINEL', 'replicas', RawByteString(FMasterName)], False);
  vList := TStringList.Create;
  try
    RALRedisParseReplicas(vReply, vList);
    FLock.Acquire;
    try
      FReplicaCache.Assign(vList);
      FReplicaStamp := RALSocketNow;
      FReplicasDirty := False;
    finally
      FLock.Release;
    end;
  finally
    vList.Free;
    vReply.Free;
  end;
end;

function TRALRedisSentinel.Replicas(AList: TStrings): IntegerRAL;
var
  vStale, vHave: boolean;
begin
  if FMasterName = '' then
    raise ERALRedisError.Create(emRedisSentinelNoMasterName);
  FLock.Acquire;
  try
    vHave := FReplicaStamp <> 0;
    vStale := FReplicasDirty or (not vHave) or
      ((FReplicaRefreshInterval > 0) and (RALSocketNow - FReplicaStamp > FReplicaRefreshInterval));
  finally
    FLock.Release;
  end;
  if vStale then
  begin
    try
      RefreshReplicas;
    except
      on E: ERALRedisErrorAuth do
        raise;
      on E: ERALRedisError do
        if not vHave then
          raise; // an old answer is better than none
    end;
  end;
  FLock.Acquire;
  try
    AList.AddStrings(FReplicaCache);
    Result := FReplicaCache.Count;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisSentinel.RunEvents(AThread: TRALRedisSentinelThread);
var
  vConn: TRALRedisConnection;
  vReply: TRALRedisReply;
  vOrder: TStringList;
  vInt, vTry: IntegerRAL;
  vLast, vWait: Int64RAL;
  vKind: string;
  vHost: StringRAL;
  vPort: IntegerRAL;
begin
  while not AThread.Terminated do
  begin
    vConn := nil;
    try
      if (FMasterName = '') then
        raise ERALRedisError.Create(emRedisSentinelNoMasterName);
      vOrder := Order;
      try
        if vOrder.Count = 0 then
          raise ERALRedisError.Create(emRedisSentinelNoSentinels);
        // the next Sentinel of the round after the one that just failed
        for vTry := 0 to vOrder.Count - 1 do
        begin
          vInt := (FEventIndex + vTry) mod vOrder.Count;
          try
            vConn := NewSentinelConnection(vOrder[vInt]);
            FEventIndex := vInt;
            Break;
          except
            on E: ERALRedisErrorAuth do
              raise;
            on E: ERALRedisError do
              vConn := nil;
          end;
        end;
        if vConn = nil then
          raise ERALRedisError.CreateFmt(emRedisSentinelUnreachable, [Trim(vOrder.CommaText)]);
      finally
        vOrder.Free;
      end;
      // a switch lost while the connection was down must not leave the cache old
      FLock.Acquire;
      try
        FCacheValid := False;
        if FInvalidatedAt = 0 then
          FInvalidatedAt := RALSocketNow;
      finally
        FLock.Release;
      end;
      try
        MasterAddress(vHost, vPort);
      except
        on E: ERALRedisErrorAuth do
          raise;
        on E: ERALRedisError do
          ; // the events below say where it is
      end;
      vConn.Send(['PSUBSCRIBE', '*']);
      FLock.Acquire;
      try
        FEventsConnected := True;
        if FEventsEverConnected then
          Inc(FStats.EventReconnects);
        FEventsEverConnected := True;
        FReplicasDirty := True;
      finally
        FLock.Release;
      end;
      vLast := RALSocketNow;
      while not AThread.Terminated do
      begin
        vReply := vConn.ReadReply(200);
        if vReply = nil then
        begin
          // quiet: a PING finds a connection that died without a word
          if (RALSocketNow - vLast) > 10000 then
          begin
            vConn.Send(['PING']);
            vLast := RALSocketNow;
          end;
          Continue;
        end;
        vLast := RALSocketNow;
        try
          if vReply.Kind = rrkError then
          begin
            FSyncText := StringRAL(vReply.Text);
            Fire(cWhatError);
          end
          else if (vReply.Kind in [rrkArray, rrkPush]) and (vReply.Count >= 4) then
          begin
            vKind := LowerCase(string(vReply[0].AsString));
            if vKind = 'pmessage' then
              HandleEvent(vReply[2].AsString, vReply[3].AsString);
          end;
        finally
          vReply.Free;
        end;
      end;
    except
      on E: Exception do
        if not AThread.Terminated then
        begin
          FSyncText := StringRAL(E.Message);
          Fire(cWhatError);
        end;
    end;
    FLock.Acquire;
    try
      FEventsConnected := False;
    finally
      FLock.Release;
    end;
    FreeAndNil(vConn);
    Inc(FEventIndex);
    vWait := 0;
    while (not AThread.Terminated) and (vWait < FReconnectInterval) do
    begin
      Sleep(50);
      Inc(vWait, 50);
    end;
  end;
end;

function TRALRedisSentinel.SentinelCall(const AArgs: array of RawByteString;
  ASkipNil: boolean): TRALRedisReply;
var
  vOrder: TStringList;
  vInt: IntegerRAL;
  vConn: TRALRedisConnection;
  vReached: boolean;
  vTried: string;
begin
  Result := nil;
  vOrder := Order;
  try
    if vOrder.Count = 0 then
      raise ERALRedisError.Create(emRedisSentinelNoSentinels);
    vReached := False;
    vTried := Trim(vOrder.CommaText);
    for vInt := 0 to vOrder.Count - 1 do
    begin
      vConn := nil;
      try
        vConn := NewSentinelConnection(vOrder[vInt]);
        try
          Result := vConn.Execute(AArgs);
        finally
          vConn.Free;
        end;
      except
        on E: ERALRedisErrorAuth do
          raise;
        on E: ERALRedisError do
        begin
          Result := nil;
          Continue;
        end;
      end;
      vReached := True;
      // an error reply or a null: this Sentinel cannot say, the next one may
      if (Result.Kind = rrkError) or (ASkipNil and Result.IsNil) then
      begin
        FreeAndNil(Result);
        Continue;
      end;
      FLock.Acquire;
      try
        if (FLastGood <> '') and (FLastGood <> vOrder[vInt]) then
          Inc(FStats.SentinelRotations);
        FLastGood := vOrder[vInt];
      finally
        FLock.Release;
      end;
      Exit;
    end;
  finally
    vOrder.Free;
  end;
  if vReached then
    raise ERALRedisError.CreateFmt(emRedisSentinelUnknownMaster, [string(FMasterName), vTried])
  else
    raise ERALRedisError.CreateFmt(emRedisSentinelUnreachable, [vTried]);
end;

procedure TRALRedisSentinel.SetActive(AValue: boolean);
var
  vThread: TRALRedisSentinelThread;
begin
  if (csLoading in ComponentState) or (csDesigning in ComponentState) then
  begin
    FActive := AValue;
    Exit;
  end;
  if AValue = (FThread <> nil) then
  begin
    FActive := AValue;
    Exit;
  end;
  if AValue then
    FThread := TRALRedisSentinelThread.Create(Self)
  else
  begin
    vThread := FThread;
    vThread.Terminate;
    vThread.WaitFor;
    FThread := nil;
    vThread.Free;
    FLock.Acquire;
    try
      FEventsConnected := False;
    finally
      FLock.Release;
    end;
  end;
  FActive := AValue;
end;

procedure TRALRedisSentinel.SetMaster(const AHost: StringRAL; APort: IntegerRAL);
var
  vChanged: boolean;
begin
  FLock.Acquire;
  try
    vChanged := FMasterKnown and ((FMasterHost <> AHost) or (FMasterPort <> APort));
    if vChanged then
    begin
      Inc(FGeneration);
      Inc(FStats.MasterSwitches);
      FStats.LastSwitchAt := Now;
    end;
    if FInvalidatedAt <> 0 then
    begin
      if vChanged then
        FStats.LastFailoverMs := RALSocketNow - FInvalidatedAt;
      FInvalidatedAt := 0;
    end;
    FMasterHost := AHost;
    FMasterPort := APort;
    FMasterKnown := True;
    FCacheValid := True;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisSentinel.SetSentinels(AValue: TStrings);
begin
  FLock.Acquire;
  try
    FSentinels.Assign(AValue);
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisSentinel.SetSSL(AValue: TRALRedisSSL);
begin
  FSSL.Assign(AValue);
end;

procedure TRALRedisSentinel.SyncDispatch;
begin
  try
    case FSyncWhat of
      cWhatSwitch:
        if Assigned(FOnMasterSwitch) then
          FOnMasterSwitch(Self, FSyncEvent.OldHost, FSyncEvent.OldPort, FSyncEvent.Host,
            FSyncEvent.Port);
      cWhatDown:
        if Assigned(FOnInstanceDown) then
          FOnInstanceDown(Self, FSyncEvent);
      cWhatUp:
        if Assigned(FOnInstanceUp) then
          FOnInstanceUp(Self, FSyncEvent);
      cWhatEvent:
        if Assigned(FOnEvent) then
          FOnEvent(Self, FSyncText, FSyncPayload);
      cWhatError:
        if Assigned(FOnError) then
          FOnError(Self, FSyncText);
    end;
  except
    // an event never stops the thread
  end;
end;

end.
