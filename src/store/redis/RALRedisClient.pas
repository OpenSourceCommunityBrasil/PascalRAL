{ A client of Redis and Valkey (RESP2 and RESP3, ACL users, TLS) with a connection
  pool any thread may share, pipelines, MULTI/EXEC and helpers for common
  commands. Pub/sub is TRALRedisSubscriber. }
unit RALRedisClient;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs, Contnrs,
  RALTypes, RALConsts, RALExceptions, RALCustomObjects, RALClient, RALSocket, RALTLS;

const
  /// The port of Redis when nobody says otherwise.
  RALRedisDefaultPort = 6379;

var
  { Longest string a Redis reply may carry, in bytes (512 MB, the server's own
    proto-max-bulk-len); a longer one is a broken reply and is refused before
    anything is allocated. 0 is no limit }
  RALRedisMaxBulkSize: Int64RAL = 536870912;
  /// Most levels of arrays, maps and attributes a Redis reply may nest (64).
  RALRedisMaxDepth: IntegerRAL = 64;

type
  /// A problem talking to the server: it cannot be reached, it closed, it did not answer.
  ERALRedisError = class(ERALException);

  { The server answered a command with an error (-ERR, -WRONGTYPE, -NOAUTH...):
    the connection is still good }
  ERALRedisReplyError = class(ERALRedisError)
  private
    FServerError: StringRAL;
  public
    /// The error as the server wrote it, its prefix included.
    property ServerError: StringRAL read FServerError;
  end;

  { The server refused the login (wrong password, no permission): nothing to try
    again, so the Sentinel retries never repeat it. The name keeps ERALRedisError first:
    code that looks at the class name still sees an ERALRedisError }
  ERALRedisErrorAuth = class(ERALRedisError);

  /// The RESP version a connection speaks.
  TRALRedisProtocol = (rp2, rp3);

  { Where TRALRedisClient reads with a Sentinel: rrmMaster (the default) only the
    master; rrmReplicaPreferred a healthy replica, the master when there is none;
    rrmReplica only replicas (emRedisNoReplica when there is none) }
  TRALRedisReadMode = (rrmMaster, rrmReplicaPreferred, rrmReplica);

  { What a reply is: rrkNil (nil, RESP3 null), rrkStatus (+OK), rrkError,
    rrkInteger, rrkString (bulk and verbatim), rrkArray, rrkMap (keys and values
    alternate in Items), rrkSet, rrkDouble, rrkBoolean, rrkBigNumber, rrkPush
    (RESP3, out of band) }
  TRALRedisReplyKind = (rrkNil, rrkStatus, rrkError, rrkInteger, rrkString, rrkArray,
    rrkMap, rrkSet, rrkDouble, rrkBoolean, rrkBigNumber, rrkPush);

  { One reply of the server, with its children for an array, a map, a set or a
    push. The caller frees what a command returns }
  TRALRedisReply = class
  private
    FInteger: Int64RAL;
    /// The children (array, map, set, push); nil when there are none.
    FItems: TObjectList;
    FKind: TRALRedisReplyKind;
    FText: RawByteString;

    function GetCount: IntegerRAL;
    function GetItem(AIndex: IntegerRAL): TRALRedisReply;
  public
    /// A reply of AKind, empty.
    constructor Create(AKind: TRALRedisReplyKind);
    /// A reply of AKind carrying AText (tests and fakes build replies with it).
    constructor CreateText(AKind: TRALRedisReplyKind; const AText: RawByteString);
    destructor Destroy; override;

    /// Adds AReply as the last child (owned).
    procedure Add(AReply: TRALRedisReply);
    /// The value as text (a number written out; '' for nil).
    function AsString: StringRAL;
    { The value of AKey in a map (or a RESP2 array of name, value pairs); nil
      when missing }
    function Find(const AKey: RawByteString): TRALRedisReply;
    /// The reply is nil (a missing key).
    function IsNil: boolean;

    { For rrkInteger and rrkBoolean (0/1): the number; a double cut to its
      integer part }
    property AsInteger: Int64RAL read FInteger;
    /// Number of children.
    property Count: IntegerRAL read GetCount;
    /// Child AIndex.
    property Items[AIndex: IntegerRAL]: TRALRedisReply read GetItem; default;
    /// What the reply is.
    property Kind: TRALRedisReplyKind read FKind;
    /// The bytes of a string, a status, an error, a double or a big number.
    property Text: RawByteString read FText;
  end;

  /// The TLS settings of a Redis connection.
  TRALRedisSSL = class(TRALSocketSSL);

  { The settings of a connection, copied by every connection made, so the
    component may change while connections from before still run }
  TRALRedisSettings = record
    /// Client name sent with CLIENT SETNAME (HELLO in RESP3).
    ClientName: StringRAL;
    /// Milliseconds a command may wait for its reply.
    CommandTimeout: IntegerRAL;
    /// Milliseconds a connection may take, the TLS handshake included.
    ConnectTimeout: IntegerRAL;
    /// Database selected after connecting.
    Database: IntegerRAL;
    /// Host name or address.
    Host: StringRAL;
    /// Password; empty sends no AUTH.
    Password: StringRAL;
    /// Port.
    Port: IntegerRAL;
    /// RESP version asked.
    Protocol: TRALRedisProtocol;
    /// User name of an ACL user; empty is the default user.
    UserName: StringRAL;
  end;

  { One connection to the server, used by one thread at a time: writes
    commands, reads replies. The pool of TRALRedisClient and the subscriber
    make them }
  TRALRedisConnection = class
  private
    /// Bytes received and not yet read.
    FBuffer: TBytes;
    /// The top of the channel stack (TLS over the socket, or the socket).
    FChannel: TRALChannel;
    /// The command timeout, in milliseconds.
    FCommandTimeout: IntegerRAL;
    /// Deadline of the reply being read (RALSocketNow).
    FDeadline: Int64RAL;
    /// The generation of the Sentinel the connection was made under.
    FGeneration: IntegerRAL;
    /// The host the connection was made to.
    FHost: StringRAL;
    /// The pool the connection returns to (nil: the client's master pool).
    FPool: TObject;
    /// The port the connection was made to.
    FPort: IntegerRAL;
    /// Start of the bytes not yet read in FBuffer.
    FHead: IntegerRAL;
    /// The RESP version agreed.
    FProtocol: TRALRedisProtocol;
    /// The version of the server (HELLO in RESP3, INFO otherwise); may be empty.
    FServerVersion: StringRAL;
    /// End of the bytes received in FBuffer.
    FTail: IntegerRAL;
    /// The TLS context of a TLS connection; nil for plain.
    FTLS: TRALTLSContext;
    /// FTLS is this connection's own (no shared context was given).
    FOwnsTLS: boolean;

    /// Reads more bytes into the buffer, waiting until the deadline.
    procedure Fill;
    { Reads ACount bytes and the CRLF after them; a large string is read
      straight into the result, never through a buffer grown to its size }
    function ReadBytes(ACount: IntegerRAL): RawByteString;
    /// Reads a line, without its CRLF.
    function ReadLine: RawByteString;
    { Reads one reply (its children too, ADepth levels down already), waiting
      until the deadline }
    function ReadValue(ADepth: IntegerRAL = 0): TRALRedisReply;
  public
    { Connects to ASettings.Host:Port (with TLS when ASSL.Enabled, the
      certificate judged by the rule of TRALClient through ASender and
      AOnCert), then says hello: HELLO 3 (falling back to RESP2 on a server that
      does not know it), AUTH, SELECT and CLIENT SETNAME as the settings ask }
    constructor Create(const ASettings: TRALRedisSettings; ASSL: TRALRedisSSL;
      ASender: TObject; AOnCert: TRALOnValidateCert; AContext: TRALTLSContext = nil);
    destructor Destroy; override;

    { Whether the connection may be used again: nothing arrived on it while it
      was idle (a close or an error would) }
    function Alive: boolean;
    /// Sends AArgs as one command and reads its reply (which may be an error reply).
    function Execute(const AArgs: array of RawByteString): TRALRedisReply;
    /// Reads the next reply, waiting up to ATimeout milliseconds; nil on timeout.
    function ReadReply(ATimeout: IntegerRAL): TRALRedisReply;
    /// Sends AArgs as one command without reading its reply.
    procedure Send(const AArgs: array of RawByteString);
    /// Sends AData as it is (commands already encoded).
    procedure SendRaw(const AData: RawByteString);

    /// The Sentinel generation the connection was made under (0 without a Sentinel).
    property Generation: IntegerRAL read FGeneration write FGeneration;
    /// The host the connection was made to.
    property Host: StringRAL read FHost;
    /// The pool the connection goes back to (set by the client).
    property Pool: TObject read FPool write FPool;
    /// The port the connection was made to.
    property Port: IntegerRAL read FPort;
    /// The RESP version agreed with the server.
    property Protocol: TRALRedisProtocol read FProtocol;
    /// The version of the server, when it said.
    property ServerVersion: StringRAL read FServerVersion;
  end;

  { What a TRALRedisClient asks of the Sentinel it is linked to: where the master is, which
    replicas are healthy, and when it changed. The client never speaks to a Sentinel itself;
    TRALRedisSentinel (RALRedisSentinel) is the one component that does }
  TRALRedisTopology = class(TRALComponent)
  protected
    /// The number of master switches seen (read by the Generation property).
    function GetGeneration: IntegerRAL; virtual; abstract;
  public
    { The address of the master. Answers from the cache; with none it asks the Sentinels.
      Raises ERALRedisError when no Sentinel can tell }
    function MasterAddress(out AHost: StringRAL; out APort: IntegerRAL): boolean; virtual; abstract;
    { Adds to AList the host:port of every healthy replica; how many }
    function Replicas(AList: TStrings): IntegerRAL; virtual; abstract;
    { The address given by MasterAddress failed: forget it, the next call asks again }
    procedure Invalidate; virtual; abstract;
    { Raised at each master switch: a client compares it with the value it saw to know that
      its pooled connections belong to an old master }
    property Generation: IntegerRAL read GetGeneration;
  end;

  /// What a TRALRedisClient did to survive failovers and to read replicas (a copy).
  TRALRedisClientStats = record
    /// Commands (or batches) sent again after a failover.
    FailoverRetries: Int64RAL;
    /// Times the client connected to a master at another address than the one before.
    MasterReconnects: Int64RAL;
    /// Commands answered by a replica.
    ReplicaReads: Int64RAL;
    /// Reads that wanted a replica and went to the master.
    ReplicaFallbacks: Int64RAL;
  end;

  { The idle connections of one address (the master, or a replica); the client owns it and
    guards it with its own lock }
  TRALRedisPool = class
  private
    FHost: StringRAL;
    FIdle: TList;
    FPort: IntegerRAL;
  public
    /// A pool for the server at AHost:APort.
    constructor Create(const AHost: StringRAL; APort: IntegerRAL);
    destructor Destroy; override;

    /// Frees the idle connections.
    procedure Clear;

    /// The idle connections, the last given back first.
    property Idle: TList read FIdle;
    /// Host of the server.
    property Host: StringRAL read FHost;
    /// Port of the server.
    property Port: IntegerRAL read FPort;
  end;

  { Makes the connections of a component: it keeps one TLS context for all of them (a new
    one loads every system CA), made again only when the SSL settings change }
  TRALRedisConnector = class
  private
    FLock: TCriticalSection;
    FSSL: TRALRedisSSL;
    FTLSContext: TRALTLSContext;
    FTLSKey: StringRAL;
    FTLSRetired: TList;
  public
    { A connector for the settings in ASSL, which the owner keeps alive (not owned) }
    constructor Create(ASSL: TRALRedisSSL);
    destructor Destroy; override;

    { A new connection with ASettings; ASender and AOnCert judge the server certificate }
    function Connect(const ASettings: TRALRedisSettings; ASender: TObject;
      AOnCert: TRALOnValidateCert): TRALRedisConnection;
  end;

  TRALRedisClient = class;

  { Commands sent together and their replies read together (one round trip):
    Add the commands, then Execute. With Transaction they run inside MULTI and
    EXEC, all or none }
  TRALRedisPipeline = class
  private
    /// The client whose connection runs the commands.
    FClient: TRALRedisClient;
    FCount: IntegerRAL;
    /// The commands encoded, in order.
    FData: RawByteString;
    /// Every command added so far is a read (safe to send again after a failover).
    FAllRead: boolean;
    FTransaction: boolean;
    /// One try at sending the batch and reading its replies.
    function RunOnce: TObjectList;
  public
    /// A pipeline of AClient; ATransaction wraps it in MULTI/EXEC.
    constructor Create(AClient: TRALRedisClient; ATransaction: boolean = False);

    /// Adds a command.
    procedure Add(const AArgs: array of RawByteString);
    { Sends every command and returns their replies in order (owned by the
      list the caller frees); a command the server refused has an rrkError
      reply, it does not raise. In a transaction, the replies of EXEC (nil
      when a WATCH aborted it) }
    function Execute: TObjectList;

    /// Commands added.
    property Count: IntegerRAL read FCount;
    /// The commands run as one transaction (MULTI/EXEC).
    property Transaction: boolean read FTransaction;
  end;

  { A Redis or Valkey server (Host, Port) for any thread: each command takes a
    connection from the pool (PoolSize idle ones are kept) and gives it back.
    Command runs any command; the helpers cover strings, keys and expiry,
    counters, hashes, lists, sets, Lua scripts and publishing. A reply that is
    an error raises ERALRedisReplyError }
  TRALRedisClient = class(TRALComponent)
  private
    FBadReplicas: TStringList;
    FClientName: StringRAL;
    FCommandTimeout: IntegerRAL;
    FConnectTimeout: IntegerRAL;
    /// Makes the connections (and keeps the TLS context they share).
    FConnector: TRALRedisConnector;
    FDatabase: IntegerRAL;
    FHost: StringRAL;
    /// The generation of FSentinel the pools belong to.
    FKnownGeneration: IntegerRAL;
    /// The address of the last master connection made (a Sentinel).
    FLastMaster: StringRAL;
    /// Guards the pools, FBadReplicas, FStats and FReplicaCursor.
    FLock: TCriticalSection;
    /// The idle connections of the master (the only pool without a Sentinel).
    FMaster: TRALRedisPool;
    FOnValidateServerCert: TRALOnValidateCert;
    FPassword: StringRAL;
    FPoolSize: IntegerRAL;
    FPort: IntegerRAL;
    FProtocol: TRALRedisProtocol;
    FReadMode: TRALRedisReadMode;
    /// The next replica to try (round robin).
    FReplicaCursor: IntegerRAL;
    /// The pools of the replicas by host:port (owned).
    FReplicaPools: TStringList;
    FRetryUnsafe: boolean;
    FSentinel: TRALRedisTopology;
    FSentinelFailoverTimeout: IntegerRAL;
    FSentinelRetryDelay: IntegerRAL;
    FSSL: TRALRedisSSL;
    FStats: TRALRedisClientStats;
    FUserName: StringRAL;

    /// A connection to AHost:APort, with the settings of the client.
    function ConnectTo(const AHost: StringRAL; APort: IntegerRAL): TRALRedisConnection;
    /// A connection to the master the Sentinel says (ROLE checked), retrying until ADeadline.
    function ConnectMaster(ADeadline: Int64RAL): TRALRedisConnection;
    /// The pool of the replica AAddress (host:port), made when missing.
    function ReplicaPool(const AAddress: StringRAL): TRALRedisPool;
    /// Runs AArgs on the master of the Sentinel, repeating what is safe to repeat.
    function CommandSentinel(const AArgs: array of RawByteString): TRALRedisReply;
    /// Runs a read on the replicas (ReadMode), the master as the mode allows.
    function CommandReplica(const AArgs: array of RawByteString): TRALRedisReply;
    /// Closes the idle connections of the master.
    procedure ClearMasterPool;
    /// Raises the ERALRedisReplyError of an error reply (freeing it).
    procedure RaiseReply(AReply: TRALRedisReply);
    /// Whether the failover retries may go on at ADeadline (and waits the retry delay).
    function CanRetry(ADeadline: Int64RAL): boolean;
    /// The Sentinel moved to another master: the pools of the old one are closed.
    procedure SyncGeneration;
    /// The address AAddress failed for reading: skipped for a few seconds.
    procedure MarkBadReplica(const AAddress: StringRAL);
    function GetGeneration: IntegerRAL;
    function GetStats: TRALRedisClientStats;
    procedure SetSentinel(AValue: TRALRedisTopology);
    procedure SetSSL(AValue: TRALRedisSSL);
    /// Adds one to ACounter (under the lock).
    procedure Count(var ACounter: Int64RAL);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { A connection from the pool, or a new one; give it back with Release
      (or free it when it broke) }
    function Acquire: TRALRedisConnection;
    /// Closes the idle connections (the busy ones close when given back).
    procedure ClearPool;
    { Runs AArgs and returns the reply, which the caller frees; an error reply
      raises ERALRedisReplyError }
    function Command(const AArgs: array of RawByteString): TRALRedisReply;
    { Runs the read AArgs where ReadMode says (a replica of the Sentinel, else the master); the
      reply, which the caller frees. Only commands that change nothing may go through it }
    function CommandRead(const AArgs: array of RawByteString): TRALRedisReply;
    /// Runs AArgs and returns the integer reply.
    function CommandInt(const AArgs: array of RawByteString): Int64RAL;
    /// Runs AArgs and returns the reply as text ('' for nil).
    function CommandText(const AArgs: array of RawByteString): RawByteString;
    /// DEL: removes AKeys; how many existed.
    function Delete(const AKeys: array of RawByteString): Int64RAL;
    { EVAL: runs the Lua AScript with AKeys and AArgs; the reply, which the
      caller frees }
    function Eval(const AScript: RawByteString;
      const AKeys, AArgs: array of RawByteString): TRALRedisReply;
    /// EXISTS: whether AKey is there.
    function Exists(const AKey: RawByteString): boolean;
    /// PEXPIRE: AKey lives AMilliseconds more; False when it is missing.
    function Expire(const AKey: RawByteString; AMilliseconds: Int64RAL): boolean;
    /// GET: the value of AKey; False when it is missing.
    function GetValue(const AKey: RawByteString; out AValue: RawByteString): boolean;
    /// HGET: the field AField of the hash AKey; False when missing.
    function HashGet(const AKey, AField: RawByteString; out AValue: RawByteString): boolean;
    /// HGETALL: the fields of the hash AKey into AList as name=value lines.
    procedure HashGetAll(const AKey: RawByteString; AList: TStrings);
    /// HSET: sets the field AField of the hash AKey; True when the field is new.
    function HashSet(const AKey, AField, AValue: RawByteString): boolean;
    /// INCRBY: adds ADelta to the integer in AKey (0 when missing); the new value.
    function Increment(const AKey: RawByteString; ADelta: Int64RAL = 1): Int64RAL;
    /// LPOP (AFromLeft) or RPOP: takes one item of the list AKey; False when empty.
    function ListPop(const AKey: RawByteString; out AValue: RawByteString;
      AFromLeft: boolean = True): boolean;
    /// LPUSH (AToLeft) or RPUSH: adds AValue to the list AKey; its new length.
    function ListPush(const AKey, AValue: RawByteString; AToLeft: boolean = False): Int64RAL;
    { LRANGE: the items of the list AKey from AStart to AStop (-1 is the last)
      into AList }
    procedure ListRange(const AKey: RawByteString; AStart, AStop: Int64RAL; AList: TStrings);
    /// A connection that is not in the pool (the subscriber's); the caller frees it.
    function NewConnection: TRALRedisConnection;
    /// Starts a pipeline (ATransaction: MULTI/EXEC) the caller frees.
    function NewPipeline(ATransaction: boolean = False): TRALRedisPipeline;
    /// PING: True when the server answers.
    function Ping: boolean;
    /// PUBLISH: sends AMessage to AChannel; how many subscribers got it.
    function Publish(const AChannel, AMessage: RawByteString): Int64RAL;
    /// Gives back a connection taken with Acquire.
    procedure Release(AConnection: TRALRedisConnection);
    { SCAN: every key that matches the glob APattern into AList (several
      round trips on a big database; keys added meanwhile may be missed) }
    procedure Scan(const APattern: RawByteString; AList: TStrings);
    /// SADD: adds AMember to the set AKey; True when it is new.
    function SetAdd(const AKey, AMember: RawByteString): boolean;
    /// SMEMBERS: the members of the set AKey into AList.
    procedure SetMembers(const AKey: RawByteString; AList: TStrings);
    /// SREM: removes AMember from the set AKey; True when it was there.
    function SetRemove(const AKey, AMember: RawByteString): boolean;
    /// The settings a new connection copies.
    function Settings: TRALRedisSettings;
    /// SET: stores AValue in AKey, for AMilliseconds when above 0.
    procedure SetValue(const AKey, AValue: RawByteString; AMilliseconds: Int64RAL = 0);
    /// PTTL: milliseconds AKey still lives; -1 without expiry, -2 when missing.
    function TimeToLive(const AKey: RawByteString): Int64RAL;
    { Adds the counters of Stats as Prometheus lines to AOutput, for the OnCollect of a
      TRALMetricsPlugin (ral_redis_client_failover_retries_total,
      ral_redis_client_replica_reads_total...) }
    procedure AddMetrics(AOutput: TStrings);
    /// What the client did to survive failovers and to read replicas (a copy).
    property Stats: TRALRedisClientStats read GetStats;
    /// The generation of the Sentinel (0 without one): changes when the master does.
    property Generation: IntegerRAL read GetGeneration;
  published
    /// Name the connections give themselves (CLIENT LIST shows it).
    property ClientName: StringRAL read FClientName write FClientName;
    /// Milliseconds a command may wait for its reply.
    property CommandTimeout: IntegerRAL read FCommandTimeout write FCommandTimeout default 10000;
    /// Milliseconds a connection may take, the TLS handshake included.
    property ConnectTimeout: IntegerRAL read FConnectTimeout write FConnectTimeout default 5000;
    /// Database number selected on every connection.
    property Database: IntegerRAL read FDatabase write FDatabase default 0;
    /// Host name or address of the server.
    property Host: StringRAL read FHost write FHost;
    /// Decides whether the server certificate is accepted (TLS); it overrides pins.
    property OnValidateServerCert: TRALOnValidateCert read FOnValidateServerCert
      write FOnValidateServerCert;
    /// Password (requirepass, or of UserName); empty sends no AUTH.
    property Password: StringRAL read FPassword write FPassword;
    /// Idle connections kept for the next commands.
    property PoolSize: IntegerRAL read FPoolSize write FPoolSize default 8;
    /// Port of the server.
    property Port: IntegerRAL read FPort write FPort default RALRedisDefaultPort;
    { RESP version: rp3 (the default) falls back to rp2 on a server older than
      Redis 6 }
    property Protocol: TRALRedisProtocol read FProtocol write FProtocol default rp3;
    { Where reads go with a Sentinel: the master (default) or the replicas; commands
      that write, scripts, pipelines and transactions always go to the master }
    property ReadMode: TRALRedisReadMode read FReadMode write FReadMode default rrmMaster;
    { Repeat a command that may already have run (a write that is not idempotent) after a
      failover. False: only what is safe to repeat is (see Wiki); the application decides the rest }
    property RetryUnsafe: boolean read FRetryUnsafe write FRetryUnsafe default False;
    { The Sentinel that tells where the master and the replicas are. With one, Host and Port
      are ignored; Password, UserName, Database, Protocol, SSL and the timeouts are those of
      the data nodes. nil: Host and Port, as always }
    property Sentinel: TRALRedisTopology read FSentinel write SetSentinel;
    { Milliseconds a command (or a connection) may keep looking for a master after a failure
      before the error goes to the caller; 0 tries once }
    property SentinelFailoverTimeout: IntegerRAL read FSentinelFailoverTimeout
      write FSentinelFailoverTimeout default 15000;
    /// Milliseconds between the attempts to find the master again.
    property SentinelRetryDelay: IntegerRAL read FSentinelRetryDelay
      write FSentinelRetryDelay default 200;
    /// TLS (rediss); off by default.
    property SSL: TRALRedisSSL read FSSL write SetSSL;
    /// ACL user; empty is the default user.
    property UserName: StringRAL read FUserName write FUserName;
  end;

/// The command AArgs in RESP (an array of bulk strings).
function RALRedisEncode(const AArgs: array of RawByteString): RawByteString;
{ Whether the command AName (any case) only reads: sending it again after a failure cannot
  change anything (GET, HGETALL, LRANGE, SMEMBERS, EXISTS, PTTL, SCAN, PING...) }
function RALRedisIsReadCommand(const AName: RawByteString): boolean;
{ Splits AText (host:port, [::1]:port, or a bare host) into AHost and APort (ADefault when it
  has no port); False for an empty host or a port outside 1..65535 }
function RALRedisSplitAddress(const AText: string; ADefaultPort: IntegerRAL;
  out AHost: StringRAL; out APort: IntegerRAL): boolean;
/// Escapes the glob characters of AText (* ? [ ] \) so it matches only itself.
function RALRedisEscapeGlob(const AText: RawByteString): RawByteString;

implementation

uses
  RALFloatText;

/// A client TLS context with the settings of ASSL.
function RALRedisNewTLSContext(ASSL: TRALRedisSSL): TRALTLSContext;
begin
  Result := TRALTLSContext.Create(mtrClient);
  try
    Result.SetMinVersion(ASSL.MinVersion);
    Result.Groups := ASSL.Groups;
    Result.ALPN := ASSL.ALPN;
    if not ASSL.UseTLSLayer(Result) then
    begin
      Result.LoadSystemCAs;
      Result.LoadCAFile(ASSL.CAFile);
      Result.UseCertificateFiles(ASSL.CertFile, ASSL.KeyFile, ASSL.KeyPassword);
    end;
  except
    Result.Free;
    raise;
  end;
end;

const
  /// The end of a RESP line.
  cCRLF: RawByteString = #13#10;

function RALRedisEncode(const AArgs: array of RawByteString): RawByteString;
var
  vInt: IntegerRAL;
begin
  Result := '*' + RawByteString(IntToStr(Length(AArgs))) + cCRLF;
  for vInt := 0 to High(AArgs) do
    Result := Result + '$' + RawByteString(IntToStr(Length(AArgs[vInt]))) + cCRLF +
      AArgs[vInt] + cCRLF;
end;

function RALRedisEscapeGlob(const AText: RawByteString): RawByteString;
var
  vInt: IntegerRAL;
begin
  Result := '';
  for vInt := 1 to Length(AText) do
  begin
    if AText[vInt] in ['*', '?', '[', ']', '\'] then
      Result := Result + '\';
    Result := Result + AText[vInt];
  end;
end;

function RALRedisIsReadCommand(const AName: RawByteString): boolean;
const
  cReads: array[0..48] of RawByteString = ('GET', 'MGET', 'STRLEN', 'GETRANGE', 'EXISTS',
    'TTL', 'PTTL', 'TYPE', 'KEYS', 'SCAN', 'HGET', 'HGETALL', 'HMGET', 'HKEYS', 'HVALS',
    'HLEN', 'HEXISTS', 'HSCAN', 'LRANGE', 'LLEN', 'LINDEX', 'SMEMBERS', 'SISMEMBER',
    'SCARD', 'SSCAN', 'SRANDMEMBER', 'ZRANGE', 'ZSCORE', 'ZCARD', 'ZRANK', 'ZCOUNT',
    'ZRANGEBYSCORE', 'ZREVRANGE', 'ZSCAN', 'PING', 'ECHO', 'DBSIZE', 'TIME', 'EVAL_RO',
    'EVALSHA_RO', 'GEOPOS', 'GEODIST', 'GEOSEARCH', 'XRANGE', 'XLEN', 'BITCOUNT',
    'GETBIT', 'PFCOUNT', 'ROLE');
var
  vInt: IntegerRAL;
  vName: RawByteString;
begin
  vName := RawByteString(UpperCase(string(AName)));
  Result := False;
  for vInt := Low(cReads) to High(cReads) do
    if cReads[vInt] = vName then
    begin
      Result := True;
      Exit;
    end;
end;

/// A reply that says the server did not run the command because it is not (yet) a usable master.
function RALRedisIsFailoverReply(const AText: RawByteString): boolean;
begin
  Result := (Pos(RawByteString('READONLY'), AText) = 1) or
    (Pos(RawByteString('LOADING'), AText) = 1) or (Pos(RawByteString('MASTERDOWN'), AText) = 1);
end;

{ TRALRedisReply }

constructor TRALRedisReply.Create(AKind: TRALRedisReplyKind);
begin
  inherited Create;
  FKind := AKind;
end;

constructor TRALRedisReply.CreateText(AKind: TRALRedisReplyKind; const AText: RawByteString);
begin
  Create(AKind);
  FText := AText;
end;

destructor TRALRedisReply.Destroy;
begin
  FreeAndNil(FItems);
  inherited Destroy;
end;

procedure TRALRedisReply.Add(AReply: TRALRedisReply);
begin
  if FItems = nil then
    FItems := TObjectList.Create(True);
  FItems.Add(AReply);
end;

function TRALRedisReply.AsString: StringRAL;
begin
  case FKind of
    rrkNil:
      Result := '';
    rrkInteger, rrkBoolean:
      Result := StringRAL(IntToStr(FInteger));
  else
    Result := StringRAL(FText);
  end;
end;

function TRALRedisReply.Find(const AKey: RawByteString): TRALRedisReply;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  vInt := 0;
  while vInt + 1 < Count do
  begin
    if Items[vInt].FText = AKey then
    begin
      Result := Items[vInt + 1];
      Exit;
    end;
    Inc(vInt, 2);
  end;
end;

function TRALRedisReply.GetCount: IntegerRAL;
begin
  if FItems = nil then
    Result := 0
  else
    Result := FItems.Count;
end;

function TRALRedisReply.GetItem(AIndex: IntegerRAL): TRALRedisReply;
begin
  Result := TRALRedisReply(FItems[AIndex]);
end;

function TRALRedisReply.IsNil: boolean;
begin
  Result := FKind = rrkNil;
end;

{ TRALRedisConnection }

constructor TRALRedisConnection.Create(const ASettings: TRALRedisSettings;
  ASSL: TRALRedisSSL; ASender: TObject; AOnCert: TRALOnValidateCert;
  AContext: TRALTLSContext);
var
  vSocket: TRALSocket;
  vTLS: TRALTLSChannel;
  vCert: TRALCertInfo;
  vName: StringRAL;
  vDeadline: Int64RAL;
  vReply: TRALRedisReply;
  vVersion: TRALRedisReply;
begin
  inherited Create;
  FHost := ASettings.Host;
  FPort := ASettings.Port;
  FCommandTimeout := ASettings.CommandTimeout;
  if FCommandTimeout <= 0 then
    FCommandTimeout := 10000;
  SetLength(FBuffer, 16384);
  vDeadline := RALSocketNow + ASettings.ConnectTimeout;
  vSocket := TRALSocket.Create;
  FChannel := TRALSocketChannel.Create(vSocket);
  try
    try
      vSocket.Connect(ASettings.Host, ASettings.Port, ASettings.ConnectTimeout);
    except
      on E: Exception do
        raise ERALRedisError.CreateFmt(emRedisConnect, [string(ASettings.Host),
          ASettings.Port, E.Message]);
    end;
    if (ASSL <> nil) and ASSL.Enabled then
    begin
      FTLS := AContext;
      if FTLS = nil then
      begin
        FTLS := RALRedisNewTLSContext(ASSL);
        FOwnsTLS := True;
      end;
      vTLS := TRALTLSChannel.Create(FChannel, FTLS);
      FChannel := vTLS;
      vName := ASSL.ServerName;
      if vName = '' then
        vName := ASettings.Host;
      if ASSL.ResumeSession then
        vTLS.SessionKey := RALTLSSessionKey(vName, ASettings.Host, ASettings.Port, ASSL.CertFile);
      vTLS.Handshake(vName, vDeadline - RALSocketNow);
      vCert := vTLS.PeerCertificate;
      if not RALTLSAcceptCertificate(ASender, ASSL, AOnCert, vCert, ASettings.Host,
           ASettings.Port) then
        raise ERALRedisError.CreateFmt(emRedisCertRefused, [string(vCert.Error)]);
    end;

    // HELLO 3 says the version, authenticates and names the connection at once
    FProtocol := rp2;
    if ASettings.Protocol = rp3 then
    begin
      if ASettings.Password <> '' then
      begin
        if ASettings.UserName <> '' then
          vName := ASettings.UserName
        else
          vName := 'default';
        if ASettings.ClientName <> '' then
          vReply := Execute(['HELLO', '3', 'AUTH', RawByteString(vName),
            RawByteString(ASettings.Password), 'SETNAME', RawByteString(ASettings.ClientName)])
        else
          vReply := Execute(['HELLO', '3', 'AUTH', RawByteString(vName),
            RawByteString(ASettings.Password)]);
      end
      else if ASettings.ClientName <> '' then
        vReply := Execute(['HELLO', '3', 'SETNAME', RawByteString(ASettings.ClientName)])
      else
        vReply := Execute(['HELLO', '3']);
      try
        if vReply.Kind <> rrkError then
        begin
          FProtocol := rp3;
          vVersion := vReply.Find('version');
          if vVersion <> nil then
            FServerVersion := vVersion.AsString;
        end
        else if Pos(RawByteString('NOAUTH'), vReply.Text) = 1 then
          raise ERALRedisErrorAuth.CreateFmt(emRedisAuthFailed, [string(vReply.Text)])
        else if (Pos(RawByteString('WRONGPASS'), vReply.Text) = 1) or
          (Pos(RawByteString('NOPERM'), vReply.Text) = 1) then
          raise ERALRedisErrorAuth.CreateFmt(emRedisAuthFailed, [string(vReply.Text)]);
        // any other error: a server before Redis 6, which goes on in RESP2
      finally
        vReply.Free;
      end;
    end;
    if FProtocol = rp2 then
    begin
      if ASettings.Password <> '' then
      begin
        if ASettings.UserName <> '' then
          vReply := Execute(['AUTH', RawByteString(ASettings.UserName),
            RawByteString(ASettings.Password)])
        else
          vReply := Execute(['AUTH', RawByteString(ASettings.Password)]);
        try
          if vReply.Kind = rrkError then
          begin
            // a server still loading its data is not a refused login: it may be tried again
            if (Pos(RawByteString('LOADING'), vReply.Text) = 1) or
              (Pos(RawByteString('MASTERDOWN'), vReply.Text) = 1) then
              raise ERALRedisError.CreateFmt(emRedisAuthFailed, [string(vReply.Text)]);
            raise ERALRedisErrorAuth.CreateFmt(emRedisAuthFailed, [string(vReply.Text)]);
          end;
        finally
          vReply.Free;
        end;
      end;
      if ASettings.ClientName <> '' then
        Execute(['CLIENT', 'SETNAME', RawByteString(ASettings.ClientName)]).Free;
    end;
    if ASettings.Database <> 0 then
    begin
      vReply := Execute(['SELECT', RawByteString(IntToStr(ASettings.Database))]);
      try
        if vReply.Kind = rrkError then
          raise ERALRedisError.CreateFmt(emRedisSelect, [ASettings.Database, string(vReply.Text)]);
      finally
        vReply.Free;
      end;
    end;
  except
    FreeAndNil(FChannel);
    if FOwnsTLS then
      FreeAndNil(FTLS);
    raise;
  end;
end;

destructor TRALRedisConnection.Destroy;
begin
  FreeAndNil(FChannel); // the stack frees down to the socket
  if FOwnsTLS then
    FreeAndNil(FTLS);
  inherited Destroy;
end;

function TRALRedisConnection.Alive: boolean;
begin
  { an idle connection has nothing to say: any event (bytes, a close, a reset,
    which Windows reports as a hang-up) means it is not good }
  Result := (FChannel <> nil) and (FHead >= FTail) and (not FChannel.HasBuffered) and
    (FChannel.Socket.WaitFor(RALPollIn, 0) = 0);
end;

function TRALRedisConnection.Execute(const AArgs: array of RawByteString): TRALRedisReply;
begin
  Send(AArgs);
  FDeadline := RALSocketNow + FCommandTimeout;
  Result := ReadValue;
  // a RESP3 push (client tracking, a message) is not the reply of the command
  while Result.Kind = rrkPush do
  begin
    Result.Free;
    Result := ReadValue;
  end;
end;

procedure TRALRedisConnection.Fill;
var
  vRead: IntegerRAL;
  vWait: Int64RAL;
begin
  if FHead > 0 then
  begin
    if FTail > FHead then
      Move(FBuffer[FHead], FBuffer[0], FTail - FHead);
    Dec(FTail, FHead);
    FHead := 0;
  end;
  if FTail = Length(FBuffer) then
    SetLength(FBuffer, Length(FBuffer) * 2);
  vWait := FDeadline - RALSocketNow;
  if vWait < 0 then
    vWait := 0;
  try
    vRead := FChannel.ReadWait(FBuffer[FTail], Length(FBuffer) - FTail, vWait);
  except
    on E: Exception do
      raise ERALRedisError.CreateFmt(emRedisRead, [E.Message]);
  end;
  if vRead = 0 then
    raise ERALRedisError.Create(emRedisClosed);
  if vRead < 0 then
    raise ERALRedisError.CreateFmt(emRedisTimeout, [FCommandTimeout]);
  Inc(FTail, vRead);
end;

function TRALRedisConnection.ReadBytes(ACount: IntegerRAL): RawByteString;
var
  vDone, vRead: IntegerRAL;
  vWait: Int64RAL;
begin
  Result := '';
  SetLength(Result, ACount);
  vDone := FTail - FHead;
  if vDone > ACount then
    vDone := ACount;
  if vDone > 0 then
    Move(FBuffer[FHead], Pointer(Result)^, vDone);
  Inc(FHead, vDone);
  while vDone < ACount do
  begin
    vWait := FDeadline - RALSocketNow;
    if vWait < 0 then
      vWait := 0;
    try
      vRead := FChannel.ReadWait(PAnsiChar(Pointer(Result))[vDone], ACount - vDone, vWait);
    except
      on E: Exception do
        raise ERALRedisError.CreateFmt(emRedisRead, [E.Message]);
    end;
    if vRead = 0 then
      raise ERALRedisError.Create(emRedisClosed);
    if vRead < 0 then
      raise ERALRedisError.CreateFmt(emRedisTimeout, [FCommandTimeout]);
    Inc(vDone, vRead);
  end;
  // the CRLF that ends the string
  while FTail - FHead < 2 do
    Fill;
  if (FBuffer[FHead] <> 13) or (FBuffer[FHead + 1] <> 10) then
    raise ERALRedisError.Create(emRedisProtocol);
  Inc(FHead, 2);
end;

function TRALRedisConnection.ReadLine: RawByteString;
var
  vInt: IntegerRAL;
begin
  Result := '';
  vInt := FHead;
  repeat
    while vInt + 1 < FTail do
    begin
      if (FBuffer[vInt] = 13) and (FBuffer[vInt + 1] = 10) then
      begin
        SetLength(Result, vInt - FHead);
        if vInt > FHead then
          Move(FBuffer[FHead], Pointer(Result)^, vInt - FHead);
        FHead := vInt + 2;
        Exit;
      end;
      Inc(vInt);
    end;
    vInt := vInt - FHead; // Fill moves the bytes to the start
    Fill;
    vInt := FHead + vInt;
  until False;
end;

function TRALRedisConnection.ReadReply(ATimeout: IntegerRAL): TRALRedisReply;
var
  vRead: IntegerRAL;
begin
  Result := nil;
  if FHead >= FTail then
  begin
    FHead := 0;
    FTail := 0;
    try
      vRead := FChannel.ReadWait(FBuffer[0], Length(FBuffer), ATimeout);
    except
      on E: Exception do
        raise ERALRedisError.CreateFmt(emRedisRead, [E.Message]);
    end;
    if vRead = 0 then
      raise ERALRedisError.Create(emRedisClosed);
    if vRead < 0 then
      Exit;
    FTail := vRead;
  end;
  FDeadline := RALSocketNow + FCommandTimeout;
  Result := ReadValue;
end;

{ The length or count of a RESP line: digits with an optional '-' (only -1
  means nil); anything else is a broken reply, never an exception of the RTL }
function RESPCount(const ALine: RawByteString): Int64RAL;
var
  vInt: IntegerRAL;
  vNegative: boolean;
begin
  Result := 0;
  vNegative := (ALine <> '') and (ALine[1] = '-');
  if (Length(ALine) - Ord(vNegative) < 1) or (Length(ALine) > 19) then
    raise ERALRedisError.Create(emRedisProtocol);
  for vInt := 1 + Ord(vNegative) to Length(ALine) do
  begin
    if not (ALine[vInt] in ['0'..'9']) then
      raise ERALRedisError.Create(emRedisProtocol);
    Result := Result * 10 + Ord(ALine[vInt]) - Ord('0');
  end;
  if vNegative then
    Result := -Result;
end;

function TRALRedisConnection.ReadValue(ADepth: IntegerRAL): TRALRedisReply;
var
  vLine: RawByteString;
  vType: AnsiChar;
  vCount, vInt: Int64RAL;
  vItems: Int64RAL;
  vFormat: TFormatSettings;
  vDouble: Double;
begin
  { a server (or whoever sits on a plain connection) decides how deep a reply
    goes: past RALRedisMaxDepth levels it is refused, before the stack is }
  if ADepth > RALRedisMaxDepth then
    raise ERALRedisError.Create(emRedisProtocol);
  repeat
    vLine := ReadLine;
    if vLine = '' then
      raise ERALRedisError.Create(emRedisProtocol);
    vType := vLine[1];
    Delete(vLine, 1, 1);
    // an attribute (RESP3) comes before a reply: read it and let it go
    if vType = '|' then
    begin
      vCount := RESPCount(vLine);
      // a while, not a for: Delphi before XE3 takes no Int64 for-loop variable
      vInt := 1;
      while vInt <= vCount * 2 do
      begin
        ReadValue(ADepth + 1).Free;
        Inc(vInt);
      end;
    end;
  until vType <> '|';
  case vType of
    '+':
      begin
        Result := TRALRedisReply.Create(rrkStatus);
        Result.FText := vLine;
      end;
    '-':
      begin
        Result := TRALRedisReply.Create(rrkError);
        Result.FText := vLine;
      end;
    ':':
      begin
        Result := TRALRedisReply.Create(rrkInteger);
        Result.FInteger := StrToInt64(string(vLine));
      end;
    '_':
      Result := TRALRedisReply.Create(rrkNil);
    '#':
      begin
        Result := TRALRedisReply.Create(rrkBoolean);
        if vLine = 't' then
          Result.FInteger := 1;
        Result.FText := vLine;
      end;
    ',':
      begin
        Result := TRALRedisReply.Create(rrkDouble);
        Result.FText := vLine;
        { the nearest double; inf and nan go to StrToFloatDef }
        if RALParseDouble(PAnsiChar(Pointer(vLine)), Length(vLine), vDouble) <> rdpNumber then
        begin
          vFormat := {$IFDEF FPC}DefaultFormatSettings{$ELSE}TFormatSettings.Create{$ENDIF};
          vFormat.DecimalSeparator := '.';
          vDouble := StrToFloatDef(string(vLine), 0, vFormat);
        end;
        Result.FInteger := Trunc(vDouble);
      end;
    '(':
      begin
        Result := TRALRedisReply.Create(rrkBigNumber);
        Result.FText := vLine;
      end;
    '$', '!', '=':
      begin
        vCount := RESPCount(vLine);
        if vCount < -1 then
          raise ERALRedisError.Create(emRedisProtocol);
        // the length is the server's word: past the limit it is refused, not allocated
        if ((RALRedisMaxBulkSize > 0) and (vCount > RALRedisMaxBulkSize)) or
           (vCount > MaxInt - 2) then
          raise ERALRedisError.Create(emRedisProtocol);
        if vCount < 0 then
          Result := TRALRedisReply.Create(rrkNil)
        else
        begin
          if vType = '!' then
            Result := TRALRedisReply.Create(rrkError)
          else
            Result := TRALRedisReply.Create(rrkString);
          Result.FText := ReadBytes(IntegerRAL(vCount));
          // a verbatim string starts with its format and a colon (txt:)
          if (vType = '=') and (Length(Result.FText) >= 4) then
            Delete(Result.FText, 1, 4);
        end;
      end;
    '*', '%', '~', '>':
      begin
        vCount := RESPCount(vLine);
        if vCount < 0 then
        begin
          Result := TRALRedisReply.Create(rrkNil);
          Exit;
        end;
        case vType of
          '%': Result := TRALRedisReply.Create(rrkMap);
          '~': Result := TRALRedisReply.Create(rrkSet);
          '>': Result := TRALRedisReply.Create(rrkPush);
        else
          Result := TRALRedisReply.Create(rrkArray);
        end;
        vItems := vCount;
        if vType = '%' then
          vItems := vCount * 2;
        try
          vInt := 1;
          while vInt <= vItems do
          begin
            Result.Add(ReadValue(ADepth + 1));
            Inc(vInt);
          end;
        except
          Result.Free;
          raise;
        end;
      end;
  else
    raise ERALRedisError.Create(emRedisProtocol);
  end;
end;

procedure TRALRedisConnection.Send(const AArgs: array of RawByteString);
begin
  SendRaw(RALRedisEncode(AArgs));
end;

procedure TRALRedisConnection.SendRaw(const AData: RawByteString);
begin
  try
    FChannel.WriteAll(Pointer(AData)^, Length(AData), FCommandTimeout);
    FChannel.Flush;
  except
    on E: ERALRedisError do
      raise;
    on E: Exception do
      raise ERALRedisError.CreateFmt(emRedisWrite, [E.Message]);
  end;
end;

{ TRALRedisPipeline }

constructor TRALRedisPipeline.Create(AClient: TRALRedisClient; ATransaction: boolean);
begin
  inherited Create;
  FAllRead := True;
  FClient := AClient;
  FTransaction := ATransaction;
end;

procedure TRALRedisPipeline.Add(const AArgs: array of RawByteString);
begin
  if (Length(AArgs) = 0) or (not RALRedisIsReadCommand(AArgs[0])) then
    FAllRead := False;
  FData := FData + RALRedisEncode(AArgs);
  Inc(FCount);
end;

function TRALRedisPipeline.Execute: TObjectList;
var
  vDeadline: Int64RAL;
begin
  if FClient.FSentinel = nil then
  begin
    Result := RunOnce;
    Exit;
  end;
  { with a Sentinel a batch goes again only when every command of it is a read: a write
    may have run before the connection broke }
  vDeadline := RALSocketNow + FClient.FSentinelFailoverTimeout;
  repeat
    try
      Result := RunOnce;
      Exit;
    except
      on E: ERALRedisReplyError do
        raise;
      on E: ERALRedisErrorAuth do
        raise;
      on E: ERALRedisError do
      begin
        FClient.FSentinel.Invalidate;
        FClient.ClearMasterPool;
        if not ((FAllRead or FClient.FRetryUnsafe) and FClient.CanRetry(vDeadline)) then
          raise;
      end;
    end;
  until False;
end;

function TRALRedisPipeline.RunOnce: TObjectList;
var
  vConn: TRALRedisConnection;
  vInt: IntegerRAL;
  vReply, vExec: TRALRedisReply;
  vData: RawByteString;
begin
  Result := TObjectList.Create(True);
  if FCount = 0 then
    Exit;
  vData := FData;
  if FTransaction then
    vData := RALRedisEncode(['MULTI']) + vData + RALRedisEncode(['EXEC']);
  vConn := FClient.Acquire;
  try
    vConn.SendRaw(vData);
    if FTransaction then
    begin
      // +OK of MULTI, +QUEUED (or an error) per command, then the array of EXEC
      vConn.ReadReply(FClient.CommandTimeout).Free;
      for vInt := 1 to FCount do
      begin
        vReply := vConn.ReadReply(FClient.CommandTimeout);
        if vReply = nil then
          raise ERALRedisError.CreateFmt(emRedisTimeout, [FClient.CommandTimeout]);
        vReply.Free;
      end;
      vExec := vConn.ReadReply(FClient.CommandTimeout);
      if vExec = nil then
        raise ERALRedisError.CreateFmt(emRedisTimeout, [FClient.CommandTimeout]);
      try
        if vExec.Kind = rrkError then
          raise ERALRedisReplyError.CreateFmt(emRedisReply, [string(vExec.Text)]);
        if vExec.IsNil then
          Result.Add(TRALRedisReply.Create(rrkNil))
        else
          // the children move to the list the caller gets
          while vExec.Count > 0 do
            Result.Add(vExec.FItems.Extract(vExec.FItems[0]));
      finally
        vExec.Free;
      end;
    end
    else
      for vInt := 1 to FCount do
      begin
        vReply := vConn.ReadReply(FClient.CommandTimeout);
        if vReply = nil then
          raise ERALRedisError.CreateFmt(emRedisTimeout, [FClient.CommandTimeout]);
        Result.Add(vReply);
      end;
    FClient.Release(vConn);
  except
    on E: ERALRedisReplyError do
    begin
      FClient.Release(vConn);
      Result.Free;
      raise;
    end;
    on E: Exception do
    begin
      vConn.Free;
      Result.Free;
      raise;
    end;
  end;
  FData := '';
  FCount := 0;
  FAllRead := True;
end;

{ TRALRedisPool }

constructor TRALRedisPool.Create(const AHost: StringRAL; APort: IntegerRAL);
begin
  inherited Create;
  FHost := AHost;
  FPort := APort;
  FIdle := TList.Create;
end;

destructor TRALRedisPool.Destroy;
begin
  Clear;
  FreeAndNil(FIdle);
  inherited Destroy;
end;

procedure TRALRedisPool.Clear;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FIdle.Count - 1 do
    TObject(FIdle[vInt]).Free;
  FIdle.Clear;
end;

{ TRALRedisConnector }

constructor TRALRedisConnector.Create(ASSL: TRALRedisSSL);
begin
  inherited Create;
  FSSL := ASSL;
  FLock := TCriticalSection.Create;
  FTLSRetired := TList.Create;
end;

destructor TRALRedisConnector.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FTLSRetired.Count - 1 do
    TObject(FTLSRetired[vInt]).Free;
  FreeAndNil(FTLSRetired);
  FreeAndNil(FTLSContext);
  FreeAndNil(FLock);
  inherited Destroy;
end;

function TRALRedisConnector.Connect(const ASettings: TRALRedisSettings; ASender: TObject;
  AOnCert: TRALOnValidateCert): TRALRedisConnection;
var
  vKey: StringRAL;
  vContext: TRALTLSContext;
begin
  vContext := nil;
  if FSSL.Enabled then
  begin
    { one context for every connection, made again only when the settings
      change: a new one loads every system CA (on Windows the whole ROOT
      store, certificate by certificate) }
    vKey := StringRAL(IntToStr(Ord(FSSL.MinVersion))) + #0 + FSSL.ALPN + #0 + FSSL.CAFile +
      #0 + FSSL.CertFile + #0 + FSSL.KeyFile + #0 + FSSL.KeyPassword + #0 +
      FSSL.TLSLayerKey;
    FLock.Acquire;
    try
      if (FTLSContext = nil) or (FTLSKey <> vKey) then
      begin
        // connections may still use the old one: it lives until the connector goes
        if FTLSContext <> nil then
          FTLSRetired.Add(FTLSContext);
        FTLSContext := nil;
        FTLSContext := RALRedisNewTLSContext(FSSL);
        FTLSKey := vKey;
      end;
      vContext := FTLSContext;
    finally
      FLock.Release;
    end;
  end;
  Result := TRALRedisConnection.Create(ASettings, FSSL, ASender, AOnCert, vContext);
end;

function RALRedisSplitAddress(const AText: string; ADefaultPort: IntegerRAL;
  out AHost: StringRAL; out APort: IntegerRAL): boolean;
var
  vText, vPort: string;
  vPos: IntegerRAL;
begin
  Result := False;
  AHost := '';
  APort := ADefaultPort;
  vText := Trim(AText);
  if vText = '' then
    Exit;
  vPort := '';
  if vText[1] = '[' then
  begin
    // [::1] or [::1]:26379
    vPos := Pos(']', vText);
    if vPos < 2 then
      Exit;
    AHost := StringRAL(Copy(vText, 2, vPos - 2));
    vPort := Copy(vText, vPos + 1, MaxInt);
    if vPort <> '' then
    begin
      if vPort[1] <> ':' then
        Exit;
      vPort := Copy(vPort, 2, MaxInt);
    end;
  end
  else
  begin
    vPos := Pos(':', vText);
    // a second colon is a bare IPv6 address with no port
    if (vPos > 0) and (Pos(':', Copy(vText, vPos + 1, MaxInt)) = 0) then
    begin
      AHost := StringRAL(Copy(vText, 1, vPos - 1));
      vPort := Copy(vText, vPos + 1, MaxInt);
    end
    else
      AHost := StringRAL(vText);
  end;
  if AHost = '' then
    Exit;
  if vPort <> '' then
  begin
    APort := StrToIntDef(vPort, 0);
    if (APort < 1) or (APort > 65535) then
      Exit;
  end;
  Result := True;
end;

{ TRALRedisClient }

constructor TRALRedisClient.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLock := TCriticalSection.Create;
  FSSL := TRALRedisSSL.Create;
  FConnector := TRALRedisConnector.Create(FSSL);
  FMaster := TRALRedisPool.Create('', 0);
  FReplicaPools := TStringList.Create;
  FBadReplicas := TStringList.Create;
  FHost := 'localhost';
  FPort := RALRedisDefaultPort;
  FProtocol := rp3;
  FPoolSize := 8;
  FConnectTimeout := 5000;
  FCommandTimeout := 10000;
  FSentinelFailoverTimeout := 15000;
  FSentinelRetryDelay := 200;
end;

destructor TRALRedisClient.Destroy;
var
  vInt: IntegerRAL;
begin
  ClearPool;
  for vInt := 0 to FReplicaPools.Count - 1 do
    FReplicaPools.Objects[vInt].Free;
  FreeAndNil(FReplicaPools);
  FreeAndNil(FBadReplicas);
  FreeAndNil(FMaster);
  FreeAndNil(FConnector);
  FreeAndNil(FLock);
  FreeAndNil(FSSL);
  inherited Destroy;
end;

function TRALRedisClient.Acquire: TRALRedisConnection;
var
  vDeadline: Int64RAL;
begin
  vDeadline := RALSocketNow + FSentinelFailoverTimeout;
  SyncGeneration;
  repeat
    Result := nil;
    FLock.Acquire;
    try
      if FMaster.Idle.Count > 0 then
      begin
        Result := TRALRedisConnection(FMaster.Idle[FMaster.Idle.Count - 1]);
        FMaster.Idle.Delete(FMaster.Idle.Count - 1);
      end;
    finally
      FLock.Release;
    end;
    if Result = nil then
    begin
      if FSentinel <> nil then
        Result := ConnectMaster(vDeadline)
      else
        Result := NewConnection;
      Result.Pool := FMaster;
      Exit;
    end;
    // one the server closed while it waited is dropped, never used
    if Result.Alive then
      Exit;
    Result.Free;
  until False;
end;

function TRALRedisClient.CanRetry(ADeadline: Int64RAL): boolean;
var
  vLeft: Int64RAL;
begin
  Result := False;
  if FSentinelFailoverTimeout <= 0 then
    Exit;
  vLeft := ADeadline - RALSocketNow;
  if vLeft <= 0 then
    Exit;
  Count(FStats.FailoverRetries);
  if vLeft > FSentinelRetryDelay then
    vLeft := FSentinelRetryDelay;
  if vLeft > 0 then
    Sleep(Integer(vLeft));
  Result := True;
end;

procedure TRALRedisClient.ClearPool;
var
  vInt: IntegerRAL;
begin
  FLock.Acquire;
  try
    FMaster.Clear;
    for vInt := 0 to FReplicaPools.Count - 1 do
      TRALRedisPool(FReplicaPools.Objects[vInt]).Clear;
  finally
    FLock.Release;
  end;
end;

function TRALRedisClient.Command(const AArgs: array of RawByteString): TRALRedisReply;
var
  vConn: TRALRedisConnection;
begin
  if FSentinel <> nil then
  begin
    Result := CommandSentinel(AArgs);
    Exit;
  end;
  vConn := Acquire;
  try
    Result := vConn.Execute(AArgs);
  except
    vConn.Free; // a broken connection never goes back
    raise;
  end;
  Release(vConn);
  if Result.Kind = rrkError then
    RaiseReply(Result);
end;

function TRALRedisClient.CommandRead(const AArgs: array of RawByteString): TRALRedisReply;
begin
  if (FSentinel <> nil) and (FReadMode <> rrmMaster) and (Length(AArgs) > 0) and
     RALRedisIsReadCommand(AArgs[0]) then
    Result := CommandReplica(AArgs)
  else
    Result := Command(AArgs);
end;

function TRALRedisClient.CommandReplica(const AArgs: array of RawByteString): TRALRedisReply;
var
  vList: TStringList;
  vInt, vStart: IntegerRAL;
  vAddress, vHost: StringRAL;
  vPort: IntegerRAL;
  vPool: TRALRedisPool;
  vConn: TRALRedisConnection;
  vTried: boolean;
begin
  Result := nil;
  vList := TStringList.Create;
  try
    try
      FSentinel.Replicas(vList);
    except
      on E: ERALRedisErrorAuth do
        raise;
      on E: ERALRedisError do
        vList.Clear; // no Sentinel answered: no replica; the mode decides
    end;
    // those that failed a moment ago are skipped
    FLock.Acquire;
    try
      for vInt := vList.Count - 1 downto 0 do
        if FBadReplicas.IndexOf(vList[vInt]) >= 0 then
          vList.Delete(vInt);
      vStart := FReplicaCursor;
      Inc(FReplicaCursor);
    finally
      FLock.Release;
    end;
    SyncGeneration;
    vTried := False;
    for vInt := 0 to vList.Count - 1 do
    begin
      vAddress := StringRAL(vList[(vStart + vInt) mod vList.Count]);
      if not RALRedisSplitAddress(string(vAddress), RALRedisDefaultPort, vHost, vPort) then
        Continue;
      vTried := True;
      vPool := ReplicaPool(vAddress);
      vConn := nil;
      FLock.Acquire;
      try
        while (vConn = nil) and (vPool.Idle.Count > 0) do
        begin
          vConn := TRALRedisConnection(vPool.Idle[vPool.Idle.Count - 1]);
          vPool.Idle.Delete(vPool.Idle.Count - 1);
          if not vConn.Alive then
            FreeAndNil(vConn);
        end;
      finally
        FLock.Release;
      end;
      try
        if vConn = nil then
        begin
          vConn := ConnectTo(vHost, vPort);
          vConn.Generation := FSentinel.Generation;
          vConn.Pool := vPool;
        end;
        try
          Result := vConn.Execute(AArgs);
        except
          vConn.Free;
          raise;
        end;
        if (Result.Kind = rrkError) and RALRedisIsFailoverReply(Result.Text) then
        begin
          // a replica still loading, or one that lost its master: another one
          vConn.Free;
          FreeAndNil(Result);
          MarkBadReplica(vAddress);
          Continue;
        end;
        Release(vConn);
        Count(FStats.ReplicaReads);
        if Result.Kind = rrkError then
          RaiseReply(Result);
        Exit;
      except
        on E: ERALRedisErrorAuth do
          raise;
        on E: ERALRedisReplyError do
          raise;
        on E: ERALRedisError do
          MarkBadReplica(vAddress);
      end;
    end;
    if (not vTried) and (FReadMode = rrmReplica) then
      raise ERALRedisError.Create(emRedisNoReplica);
    if FReadMode = rrmReplica then
      raise ERALRedisError.Create(emRedisNoReplica);
  finally
    vList.Free;
  end;
  // preferred: the master answers
  Count(FStats.ReplicaFallbacks);
  Result := Command(AArgs);
end;

function TRALRedisClient.CommandSentinel(const AArgs: array of RawByteString): TRALRedisReply;
var
  vConn: TRALRedisConnection;
  vDeadline: Int64RAL;
  vSafe: boolean;
begin
  vDeadline := RALSocketNow + FSentinelFailoverTimeout;
  vSafe := (Length(AArgs) > 0) and RALRedisIsReadCommand(AArgs[0]);
  repeat
    // nothing was sent while the connection is made: it may be tried again whatever the command
    vConn := Acquire;
    try
      Result := vConn.Execute(AArgs);
    except
      on E: Exception do
      begin
        vConn.Free;
        { the command may have run: only a read (or RetryUnsafe) is sent again; the old
          master is forgotten either way }
        FSentinel.Invalidate;
        ClearMasterPool;
        if (vSafe or FRetryUnsafe) and (not (E is ERALRedisErrorAuth)) and CanRetry(vDeadline) then
          Continue;
        raise;
      end;
    end;
    if (Result.Kind = rrkError) and RALRedisIsFailoverReply(Result.Text) then
    begin
      // the server did not run the command (-READONLY, -LOADING, -MASTERDOWN): always safe
      vConn.Free;
      FSentinel.Invalidate;
      ClearMasterPool;
      if CanRetry(vDeadline) then
      begin
        FreeAndNil(Result);
        Continue;
      end;
      RaiseReply(Result);
    end;
    Release(vConn);
    if Result.Kind = rrkError then
      RaiseReply(Result);
    Exit;
  until False;
end;

function TRALRedisClient.ConnectMaster(ADeadline: Int64RAL): TRALRedisConnection;
var
  vHost: StringRAL;
  vPort: IntegerRAL;
  vGen: IntegerRAL;
  vAddress: StringRAL;
  vReply: TRALRedisReply;
  vRole: string;
begin
  repeat
    // read before asking, so a switch in between only makes the connection look older
    vGen := FSentinel.Generation;
    try
      FSentinel.MasterAddress(vHost, vPort);
      Result := ConnectTo(vHost, vPort);
      try
        // the Sentinel may be a step behind: an ex-master says replica, and is not used
        vReply := Result.Execute(['ROLE']);
        try
          if (vReply.Kind = rrkArray) and (vReply.Count > 0) then
          begin
            vRole := LowerCase(string(vReply[0].AsString));
            if vRole <> 'master' then
              raise ERALRedisError.CreateFmt(emRedisSentinelRoleMismatch,
                [string(vHost), vPort, vRole]);
          end;
        finally
          vReply.Free;
        end;
      except
        Result.Free;
        raise;
      end;
      Result.Generation := vGen;
      vAddress := vHost + ':' + StringRAL(IntToStr(vPort));
      FLock.Acquire;
      try
        if (FLastMaster <> '') and (FLastMaster <> vAddress) then
          Inc(FStats.MasterReconnects);
        FLastMaster := vAddress;
      finally
        FLock.Release;
      end;
      Exit;
    except
      on E: ERALRedisErrorAuth do
        raise;
      on E: ERALRedisError do
      begin
        FSentinel.Invalidate;
        if not CanRetry(ADeadline) then
          raise;
      end;
    end;
  until False;
end;

function TRALRedisClient.ConnectTo(const AHost: StringRAL; APort: IntegerRAL): TRALRedisConnection;
var
  vSettings: TRALRedisSettings;
begin
  vSettings := Settings;
  vSettings.Host := AHost;
  vSettings.Port := APort;
  Result := FConnector.Connect(vSettings, Self, FOnValidateServerCert);
end;

procedure TRALRedisClient.ClearMasterPool;
begin
  FLock.Acquire;
  try
    FMaster.Clear;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisClient.Count(var ACounter: Int64RAL);
begin
  FLock.Acquire;
  try
    Inc(ACounter);
  finally
    FLock.Release;
  end;
end;

function TRALRedisClient.GetGeneration: IntegerRAL;
begin
  if FSentinel <> nil then
    Result := FSentinel.Generation
  else
    Result := 0;
end;

procedure TRALRedisClient.AddMetrics(AOutput: TStrings);
var
  vStats: TRALRedisClientStats;
begin
  vStats := Stats;
  AOutput.Add('# TYPE ral_redis_client_failover_retries_total counter');
  AOutput.Add('ral_redis_client_failover_retries_total ' + IntToStr(vStats.FailoverRetries));
  AOutput.Add('# TYPE ral_redis_client_master_reconnects_total counter');
  AOutput.Add('ral_redis_client_master_reconnects_total ' + IntToStr(vStats.MasterReconnects));
  AOutput.Add('# TYPE ral_redis_client_replica_reads_total counter');
  AOutput.Add('ral_redis_client_replica_reads_total ' + IntToStr(vStats.ReplicaReads));
  AOutput.Add('# TYPE ral_redis_client_replica_fallbacks_total counter');
  AOutput.Add('ral_redis_client_replica_fallbacks_total ' + IntToStr(vStats.ReplicaFallbacks));
end;

function TRALRedisClient.GetStats: TRALRedisClientStats;
begin
  FLock.Acquire;
  try
    Result := FStats;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisClient.MarkBadReplica(const AAddress: StringRAL);
var
  vInt: IntegerRAL;
begin
  FLock.Acquire;
  try
    if FBadReplicas.IndexOf(string(AAddress)) < 0 then
      FBadReplicas.Add(string(AAddress));
    // forgotten after a few skipped reads, so a replica that came back is used again
    while FBadReplicas.Count > 8 do
      FBadReplicas.Delete(0);
    vInt := FReplicaPools.IndexOf(string(AAddress));
    if vInt >= 0 then
      TRALRedisPool(FReplicaPools.Objects[vInt]).Clear;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisClient.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FSentinel) then
  begin
    FSentinel := nil;
    ClearPool;
  end;
end;

procedure TRALRedisClient.RaiseReply(AReply: TRALRedisReply);
var
  vError: StringRAL;
  vRaise: ERALRedisReplyError;
begin
  vError := StringRAL(AReply.Text);
  AReply.Free;
  vRaise := ERALRedisReplyError.CreateFmt(emRedisReply, [string(vError)]);
  vRaise.FServerError := vError;
  raise vRaise;
end;

function TRALRedisClient.ReplicaPool(const AAddress: StringRAL): TRALRedisPool;
var
  vInt: IntegerRAL;
  vHost: StringRAL;
  vPort: IntegerRAL;
begin
  FLock.Acquire;
  try
    vInt := FReplicaPools.IndexOf(string(AAddress));
    if vInt >= 0 then
      Result := TRALRedisPool(FReplicaPools.Objects[vInt])
    else
    begin
      RALRedisSplitAddress(string(AAddress), RALRedisDefaultPort, vHost, vPort);
      Result := TRALRedisPool.Create(vHost, vPort);
      FReplicaPools.AddObject(string(AAddress), Result);
    end;
  finally
    FLock.Release;
  end;
end;

procedure TRALRedisClient.SetSentinel(AValue: TRALRedisTopology);
begin
  if FSentinel = AValue then
    Exit;
  if FSentinel <> nil then
    FSentinel.RemoveFreeNotification(Self);
  FSentinel := AValue;
  if FSentinel <> nil then
  begin
    FSentinel.FreeNotification(Self);
    FKnownGeneration := FSentinel.Generation;
  end;
  // what was pooled belongs to the old way of finding the server
  ClearPool;
  FLastMaster := '';
end;

procedure TRALRedisClient.SyncGeneration;
var
  vGen, vInt: IntegerRAL;
begin
  if FSentinel = nil then
    Exit;
  vGen := FSentinel.Generation;
  if vGen = FKnownGeneration then
    Exit;
  FLock.Acquire;
  try
    if vGen <> FKnownGeneration then
    begin
      FKnownGeneration := vGen;
      FMaster.Clear;
      for vInt := 0 to FReplicaPools.Count - 1 do
        TRALRedisPool(FReplicaPools.Objects[vInt]).Clear;
      FBadReplicas.Clear;
    end;
  finally
    FLock.Release;
  end;
end;

function TRALRedisClient.CommandInt(const AArgs: array of RawByteString): Int64RAL;
var
  vReply: TRALRedisReply;
begin
  vReply := Command(AArgs);
  try
    if vReply.Kind in [rrkInteger, rrkBoolean, rrkDouble] then
      Result := vReply.AsInteger
    else
      Result := StrToInt64Def(string(vReply.Text), 0);
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.CommandText(const AArgs: array of RawByteString): RawByteString;
var
  vReply: TRALRedisReply;
begin
  vReply := Command(AArgs);
  try
    if vReply.Kind in [rrkInteger, rrkBoolean] then
      Result := RawByteString(IntToStr(vReply.AsInteger))
    else
      Result := vReply.Text;
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.Delete(const AKeys: array of RawByteString): Int64RAL;
var
  vArgs: array of RawByteString;
  vInt: IntegerRAL;
begin
  SetLength(vArgs, Length(AKeys) + 1);
  vArgs[0] := 'DEL';
  for vInt := 0 to High(AKeys) do
    vArgs[vInt + 1] := AKeys[vInt];
  Result := CommandInt(vArgs);
end;

function TRALRedisClient.Eval(const AScript: RawByteString;
  const AKeys, AArgs: array of RawByteString): TRALRedisReply;
var
  vArgs: array of RawByteString;
  vInt, vPos: IntegerRAL;
begin
  SetLength(vArgs, 3 + Length(AKeys) + Length(AArgs));
  vArgs[0] := 'EVAL';
  vArgs[1] := AScript;
  vArgs[2] := RawByteString(IntToStr(Length(AKeys)));
  vPos := 3;
  for vInt := 0 to High(AKeys) do
  begin
    vArgs[vPos] := AKeys[vInt];
    Inc(vPos);
  end;
  for vInt := 0 to High(AArgs) do
  begin
    vArgs[vPos] := AArgs[vInt];
    Inc(vPos);
  end;
  Result := Command(vArgs);
end;

function TRALRedisClient.Exists(const AKey: RawByteString): boolean;
var
  vReply: TRALRedisReply;
begin
  vReply := CommandRead(['EXISTS', AKey]);
  try
    Result := vReply.AsInteger > 0;
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.Expire(const AKey: RawByteString; AMilliseconds: Int64RAL): boolean;
begin
  Result := CommandInt(['PEXPIRE', AKey, RawByteString(IntToStr(AMilliseconds))]) = 1;
end;

function TRALRedisClient.GetValue(const AKey: RawByteString; out AValue: RawByteString): boolean;
var
  vReply: TRALRedisReply;
begin
  vReply := CommandRead(['GET', AKey]);
  try
    Result := not vReply.IsNil;
    AValue := vReply.Text;
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.HashGet(const AKey, AField: RawByteString;
  out AValue: RawByteString): boolean;
var
  vReply: TRALRedisReply;
begin
  vReply := CommandRead(['HGET', AKey, AField]);
  try
    Result := not vReply.IsNil;
    AValue := vReply.Text;
  finally
    vReply.Free;
  end;
end;

procedure TRALRedisClient.HashGetAll(const AKey: RawByteString; AList: TStrings);
var
  vReply: TRALRedisReply;
  vInt: IntegerRAL;
begin
  vReply := CommandRead(['HGETALL', AKey]);
  try
    vInt := 0;
    while vInt + 1 < vReply.Count do
    begin
      AList.Add(string(vReply[vInt].AsString) + '=' + string(vReply[vInt + 1].AsString));
      Inc(vInt, 2);
    end;
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.HashSet(const AKey, AField, AValue: RawByteString): boolean;
begin
  Result := CommandInt(['HSET', AKey, AField, AValue]) = 1;
end;

function TRALRedisClient.Increment(const AKey: RawByteString; ADelta: Int64RAL): Int64RAL;
begin
  Result := CommandInt(['INCRBY', AKey, RawByteString(IntToStr(ADelta))]);
end;

function TRALRedisClient.ListPop(const AKey: RawByteString; out AValue: RawByteString;
  AFromLeft: boolean): boolean;
var
  vReply: TRALRedisReply;
begin
  if AFromLeft then
    vReply := Command(['LPOP', AKey])
  else
    vReply := Command(['RPOP', AKey]);
  try
    Result := not vReply.IsNil;
    AValue := vReply.Text;
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.ListPush(const AKey, AValue: RawByteString; AToLeft: boolean): Int64RAL;
begin
  if AToLeft then
    Result := CommandInt(['LPUSH', AKey, AValue])
  else
    Result := CommandInt(['RPUSH', AKey, AValue]);
end;

procedure TRALRedisClient.ListRange(const AKey: RawByteString; AStart, AStop: Int64RAL;
  AList: TStrings);
var
  vReply: TRALRedisReply;
  vInt: IntegerRAL;
begin
  vReply := CommandRead(['LRANGE', AKey, RawByteString(IntToStr(AStart)),
    RawByteString(IntToStr(AStop))]);
  try
    for vInt := 0 to vReply.Count - 1 do
      AList.Add(string(vReply[vInt].AsString));
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.NewConnection: TRALRedisConnection;
begin
  if FSentinel <> nil then
  begin
    SyncGeneration;
    Result := ConnectMaster(RALSocketNow + FSentinelFailoverTimeout);
  end
  else
    Result := ConnectTo(FHost, FPort);
end;

function TRALRedisClient.NewPipeline(ATransaction: boolean): TRALRedisPipeline;
begin
  Result := TRALRedisPipeline.Create(Self, ATransaction);
end;

function TRALRedisClient.Ping: boolean;
begin
  Result := CommandText(['PING']) = 'PONG';
end;

function TRALRedisClient.Publish(const AChannel, AMessage: RawByteString): Int64RAL;
begin
  Result := CommandInt(['PUBLISH', AChannel, AMessage]);
end;

procedure TRALRedisClient.Release(AConnection: TRALRedisConnection);
var
  vPool: TRALRedisPool;
begin
  if AConnection = nil then
    Exit;
  vPool := TRALRedisPool(AConnection.Pool);
  if vPool = nil then
    vPool := FMaster;
  // one made under an older master never goes back
  if (FSentinel <> nil) and (AConnection.Generation <> FSentinel.Generation) then
  begin
    AConnection.Free;
    Exit;
  end;
  FLock.Acquire;
  try
    if vPool.Idle.Count < FPoolSize then
    begin
      vPool.Idle.Add(AConnection);
      AConnection := nil;
    end;
  finally
    FLock.Release;
  end;
  AConnection.Free;
end;

procedure TRALRedisClient.Scan(const APattern: RawByteString; AList: TStrings);
var
  vCursor: RawByteString;
  vReply: TRALRedisReply;
  vInt: IntegerRAL;
begin
  vCursor := '0';
  repeat
    vReply := Command(['SCAN', vCursor, 'MATCH', APattern, 'COUNT', '500']);
    try
      vCursor := vReply[0].Text;
      for vInt := 0 to vReply[1].Count - 1 do
        AList.Add(string(vReply[1][vInt].Text));
    finally
      vReply.Free;
    end;
  until vCursor = '0';
end;

function TRALRedisClient.SetAdd(const AKey, AMember: RawByteString): boolean;
begin
  Result := CommandInt(['SADD', AKey, AMember]) = 1;
end;

procedure TRALRedisClient.SetMembers(const AKey: RawByteString; AList: TStrings);
var
  vReply: TRALRedisReply;
  vInt: IntegerRAL;
begin
  vReply := CommandRead(['SMEMBERS', AKey]);
  try
    for vInt := 0 to vReply.Count - 1 do
      AList.Add(string(vReply[vInt].AsString));
  finally
    vReply.Free;
  end;
end;

function TRALRedisClient.SetRemove(const AKey, AMember: RawByteString): boolean;
begin
  Result := CommandInt(['SREM', AKey, AMember]) = 1;
end;

procedure TRALRedisClient.SetSSL(AValue: TRALRedisSSL);
begin
  FSSL.Assign(AValue);
end;

procedure TRALRedisClient.SetValue(const AKey, AValue: RawByteString; AMilliseconds: Int64RAL);
begin
  if AMilliseconds > 0 then
    Command(['SET', AKey, AValue, 'PX', RawByteString(IntToStr(AMilliseconds))]).Free
  else
    Command(['SET', AKey, AValue]).Free;
end;

function TRALRedisClient.Settings: TRALRedisSettings;
begin
  Result.ClientName := FClientName;
  Result.CommandTimeout := FCommandTimeout;
  Result.ConnectTimeout := FConnectTimeout;
  Result.Database := FDatabase;
  Result.Host := FHost;
  Result.Password := FPassword;
  Result.Port := FPort;
  Result.Protocol := FProtocol;
  Result.UserName := FUserName;
end;

function TRALRedisClient.TimeToLive(const AKey: RawByteString): Int64RAL;
var
  vReply: TRALRedisReply;
begin
  vReply := CommandRead(['PTTL', AKey]);
  try
    Result := vReply.AsInteger;
  finally
    vReply.Free;
  end;
end;

end.
