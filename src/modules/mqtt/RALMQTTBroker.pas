{ The MQTT broker: MQTT 3.1.1 and 5.0 on TCP, TLS, WebSocket and secure
  WebSocket, a TRALServer descendant so the security plugins, the
  authenticators and RALSelfSigned of the RAL work on it unchanged (D13):
  each CONNECT goes through them as a request to an internal route.
  Connections are served by a few threads, each waiting with poll() on a
  share of them (D11); sessions, subscriptions and retained messages live
  under one lock and, by default, in a journal on disk (D17). }
unit RALMQTTBroker;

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
  RALTypes, RALConsts, RALTools, RALServer, RALRequest, RALResponse, RALRoutes, RALPlugin,
  RALBase64, RALMQTTTypes, RALMQTTPacket, RALMQTTTopic, RALSocket, RALSocketLoop,
  RALTLS, RALTLSLayer, RALWebSocket, RALMQTTAuth, RALMQTTSession, RALMQTTStore, RALMQTTBrokerStore;

type
  TRALMQTTBroker = class;
  TRALMQTTBrokerConnection = class;
  TRALMQTTBrokerSession = class;

  /// What a permission rule allows or forbids.
  TRALMQTTAccess = (
    /// Subscribing and receiving.
    maRead,
    /// Publishing.
    maWrite,
    /// Both.
    maReadWrite);

  { A rule of TRALMQTTBroker.Permissions. The first rule that applies to the
    client and the topic decides; with rules and none applying, the answer is
    no. '%u' and '%c' in TopicFilter stand for the user and the client
    identifier as one literal level: a rule with them does not apply to an
    empty value nor to one holding '+', '#' or '/' (CVE-2017-7650). '*' in User
    or ClientID is anyone }
  TRALMQTTPermissionItem = class(TCollectionItem)
  private
    FAccess: TRALMQTTAccess;
    FAllow: boolean;
    FClientID: StringRAL;
    /// TopicFilter holds '%c'.
    FHasClient: boolean;
    /// TopicFilter holds '%u'.
    FHasUser: boolean;
    /// Levels in FLevels.
    FLevelCount: IntegerRAL;
    /// TopicFilter split at '/' once, when it is set.
    FLevels: TRALMQTTLevels;
    FTopicFilter: StringRAL;
    FUser: StringRAL;

    { Whether the rule's filter, '%u' and '%c' read as AUser and AClientID,
      matches the topic split in ALevels (a filter at subscription time is
      matched as a topic) }
    function Covers(const ALevels: TRALMQTTLevels; ACount: IntegerRAL;
      const AUser, AClientID: StringRAL): boolean;
    procedure SetTopicFilter(const AValue: StringRAL);
  protected
    function GetDisplayName: string; override;
  public
    constructor Create(ACollection: TCollection); override;

    procedure Assign(Source: TPersistent); override;
  published
    /// What the rule is about.
    property Access: TRALMQTTAccess read FAccess write FAccess default maReadWrite;
    /// Allows (True) or forbids.
    property Allow: boolean read FAllow write FAllow default True;
    /// Client identifier it applies to; '*' or empty is any.
    property ClientID: StringRAL read FClientID write FClientID;
    /// Topics it covers (wildcards allowed, %u and %c replaced).
    property TopicFilter: StringRAL read FTopicFilter write SetTopicFilter;
    /// User it applies to (case-sensitive); '*' or empty is any.
    property User: StringRAL read FUser write FUser;
  end;

  /// The permission rules of a broker.
  TRALMQTTPermissions = class(TOwnedCollection)
  private
    function GetItem(AIndex: IntegerRAL): TRALMQTTPermissionItem;
  public
    /// A new rule.
    function Add: TRALMQTTPermissionItem;
    { Whether AUser/AClientID may AAccess ATopic (a Topic Name, or for maRead
      at subscription time a Topic Filter); True with no rules at all }
    function Allowed(const AUser, AClientID, ATopic: StringRAL; AAccess: TRALMQTTAccess): boolean;
    { Allowed for a topic already split (RALMQTTSplitLevels): the broker splits
      a message once for all its subscribers }
    function AllowedLevels(const AUser, AClientID: StringRAL; const ALevels: TRALMQTTLevels;
      ACount: IntegerRAL; AAccess: TRALMQTTAccess): boolean;

    /// Permission AIndex.
    property Items[AIndex: IntegerRAL]: TRALMQTTPermissionItem read GetItem; default;
  end;

  /// TLS of the broker's TLS port and of secure WebSocket.
  TRALMQTTBrokerSSL = class(TRALSSL)
  private
    FALPN: StringRAL;
    FCAFile: StringRAL;
    FCertFile: StringRAL;
    FCertPEM: StringRAL;
    FKeyFile: StringRAL;
    FKeyPassword: StringRAL;
    FKeyPEM: StringRAL;
    FGroups: StringRAL;
    FMinVersion: TRALTLSVersion;
    FRequireClientCert: boolean;
  protected
    procedure AssignTo(Dest: TPersistent); override;
  public
    constructor Create;

    /// Certificate as PEM text (set by SetTLSCertificate, RALSelfSigned).
    property CertPEM: StringRAL read FCertPEM write FCertPEM;
    /// Key as PEM text.
    property KeyPEM: StringRAL read FKeyPEM write FKeyPEM;
  published
    /// ALPN protocols the broker accepts (comma separated); 'mqtt' by default.
    property ALPN: StringRAL read FALPN write FALPN;
    /// CA of the client certificates (mutual TLS).
    property CAFile: StringRAL read FCAFile write FCAFile;
    /// Certificate of the broker (PEM, with its chain).
    property CertFile: StringRAL read FCertFile write FCertFile;
    /// Private key (PEM).
    property KeyFile: StringRAL read FKeyFile write FKeyFile;
    /// Password of KeyFile.
    property KeyPassword: StringRAL read FKeyPassword write FKeyPassword;
    { Key exchange groups in order of preference, as OpenSSL names them
      ('X25519MLKEM768:X25519'); the hybrid post-quantum ones need OpenSSL 3.5.
      Empty keeps the library's own list. }
    property Groups: StringRAL read FGroups write FGroups;
    /// Lowest TLS version.
    property MinVersion: TRALTLSVersion read FMinVersion write FMinVersion default mtv12;
    /// Clients must show a certificate from CAFile.
    property RequireClientCert: boolean read FRequireClientCert write FRequireClientCert default False;
  end;

  { A client as the broker's events see it: who, from where, with what. Valid
    during the event only }
  TRALMQTTBrokerClient = class
  private
    FAddress: StringRAL;
    FCleanStart: boolean;
    FClientID: StringRAL;
    FKeepAlive: Word;
    FListener: StringRAL;
    FPort: IntegerRAL;
    FProperties: TRALMQTTProperties;
    FUser: StringRAL;
    FUserName: StringRAL;
    FVersion: TRALMQTTVersion;
  public
    constructor Create;
    destructor Destroy; override;

    /// Address of the client.
    property Address: StringRAL read FAddress;
    /// Clean Start of the CONNECT.
    property CleanStart: boolean read FCleanStart;
    /// Client identifier.
    property ClientID: StringRAL read FClientID;
    /// Keep Alive asked.
    property KeepAlive: Word read FKeepAlive;
    /// 'tcp', 'tls', 'ws', 'wss'.
    property Listener: StringRAL read FListener;
    /// Port of the client.
    property Port: IntegerRAL read FPort;
    /// Properties of the CONNECT (5.0).
    property Properties: TRALMQTTProperties read FProperties;
    { User the permissions judge and the client identifier belongs to: the one
      the authentication proved (the authenticator's identity, the entry of
      Users, the SCRAM user), empty when nothing proved one (anonymous). An
      OnConnect or OnAuthChallenge handler that authenticates the client itself
      may set it; when an OnConnect handler accepts a client nothing else
      proved and leaves it empty, the declared UserName becomes it (the
      application judged that name). Otherwise the declared UserName never
      counts on its own }
    property User: StringRAL read FUser write FUser;
    /// User name the CONNECT declared.
    property UserName: StringRAL read FUserName;
    /// Version spoken.
    property Version: TRALMQTTVersion read FVersion;
  end;

  { A message going through the broker. The broker shares one instance among
    the subscribers; OnPublish may change it before that }
  TRALMQTTBrokerMessage = class
  private
    /// Tick it expires at; 0 when it does not.
    FExpiresAt: Int64RAL;
    { Its journal identifier in the routing pass that runs (DataPut): the
      sessions of one pass refer to one record; 0 until one needs it }
    FJournalData: Int64RAL;
    FPayload: TBytes;
    FProperties: TRALMQTTProperties;
    /// Session that published it; nil for the broker's own.
    FPublisher: TRALMQTTBrokerSession;
    FQoS: TRALMQTTQoS;
    /// Tick it was received.
    FReceived: Int64RAL;
    /// Holders of the message; the last frees it.
    FRefCount: IntegerRAL;
    FRetain: boolean;
    FTopic: StringRAL;
    { The 5.0 properties as a PUBLISH carries them, without their length, the
      Message Expiry and the Subscription Identifiers (those change per copy) }
    FWireProps: TBytes;
    /// FWireProps and FWireTopic are built.
    FWireReady: boolean;
    /// The Topic Name as a PUBLISH carries it: length and UTF-8.
    FWireTopic: TBytes;

    { Builds the parts every copy of the message shares, once: each PUBLISH is
      then written straight into the connection's outbox (under the broker's lock) }
    procedure PrepareWire;
    procedure SetTopic(const AValue: StringRAL);
  public
    constructor Create;
    destructor Destroy; override;

    /// One more holder.
    procedure AddRef;
    /// The content as text.
    function AsString: StringRAL;
    /// True when its Message Expiry passed.
    function Expired: boolean;
    /// Seconds of expiry left, for the copy sent [MQTT-3.3.2-6].
    function ExpiryLeft: Cardinal;
    /// One holder less; freed at zero.
    procedure Release;

    /// Content.
    property Payload: TBytes read FPayload write FPayload;
    /// Properties (5.0): Content Type, Response Topic, User Properties...
    property Properties: TRALMQTTProperties read FProperties;
    /// QoS it was published with.
    property QoS: TRALMQTTQoS read FQoS write FQoS;
    /// RETAIN as published.
    property Retain: boolean read FRetain write FRetain;
    /// Topic Name.
    property Topic: StringRAL read FTopic write SetTopic;
  end;

  /// A connection may go on (AReasonCode 0) or is refused with AReasonCode.
  TRALMQTTBrokerConnectEvent = procedure(Sender: TObject; AClient: TRALMQTTBrokerClient;
    var AReasonCode: Byte) of object;
  /// A client left, with the reason code.
  TRALMQTTBrokerDisconnectEvent = procedure(Sender: TObject; AClient: TRALMQTTBrokerClient;
    AReasonCode: Byte) of object;
  { A client publishes: AMessage may be changed; AReasonCode >= 0x80 refuses
    it; ADiscard accepts it without delivering }
  TRALMQTTBrokerPublishEvent = procedure(Sender: TObject; AClient: TRALMQTTBrokerClient;
    AMessage: TRALMQTTBrokerMessage; var AReasonCode: Byte; var ADiscard: boolean) of object;
  /// A client subscribes: AQoS may be lowered; AReasonCode >= 0x80 refuses.
  TRALMQTTBrokerSubscribeEvent = procedure(Sender: TObject; AClient: TRALMQTTBrokerClient;
    const ATopicFilter: StringRAL; var AQoS: TRALMQTTQoS; var AReasonCode: Byte) of object;
  /// Every message routed (from a client or from the broker); only to look at.
  TRALMQTTBrokerMessageEvent = procedure(Sender: TObject; AMessage: TRALMQTTBrokerMessage) of object;
  /// Credential of a SCRAM user; AFound False for an unknown user.
  TRALMQTTBrokerSCRAMEvent = procedure(Sender: TObject; const AUserName: StringRAL;
    var ACredential: TRALMQTTSCRAMCredential; var AFound: boolean) of object;
  /// Result of a step of a custom enhanced authentication.
  TRALMQTTAuthStepResult = (masContinue, masSuccess, masFail);
  { A step of an enhanced authentication of a method the broker does not
    know: answer AResponse and say how it ends }
  TRALMQTTBrokerAuthEvent = procedure(Sender: TObject; AClient: TRALMQTTBrokerClient;
    const AMethod: StringRAL; AStep: IntegerRAL; const AData: TBytes; var AResponse: TBytes;
    var AResult: TRALMQTTAuthStepResult) of object;

  { A message waiting for a client of an extension (MQTT-SN): the message
    (held), the QoS and RETAIN of this copy. Freeing it lets the message go }
  TRALMQTTBrokerDelivery = class
  private
    FMessage: TRALMQTTBrokerMessage;
    FQoS: TRALMQTTQoS;
    FRetain: boolean;
  public
    destructor Destroy; override;

    /// The message.
    property Message: TRALMQTTBrokerMessage read FMessage;
    /// QoS of this copy.
    property QoS: TRALMQTTQoS read FQoS;
    /// RETAIN of this copy.
    property Retain: boolean read FRetain;
  end;

  /// Objects of a TRALMQTTRing or of a table.
  TRALMQTTObjects = array of TObject;

  { A list on a ring buffer (the queue of a session): adding at the end and
    taking the first cost O(1), taking one from the middle shifts the shorter
    side. Not thread-safe }
  TRALMQTTRing = class
  private
    FCount: IntegerRAL;
    /// Slot of the first item.
    FHead: IntegerRAL;
    /// The slots, 2^n of them.
    FItems: TRALMQTTObjects;

    function GetItem(AIndex: IntegerRAL): TObject;
    /// Makes room for ACapacity items, in order from slot 0.
    procedure Grow(ACapacity: IntegerRAL);
    procedure SetCount(AValue: IntegerRAL);
    procedure SetItem(AIndex: IntegerRAL; AValue: TObject);
  public
    /// Adds AItem at the end.
    procedure Add(AItem: TObject);
    /// Takes the item AIndex out of the list (it is not freed).
    procedure Delete(AIndex: IntegerRAL);
    /// Takes the first ACount items out of the list (not freed), in O(ACount).
    procedure DeleteFirst(ACount: IntegerRAL);
    { Puts ACount nil items in front of the first, in O(ACount): the items keep
      their order after them }
    procedure InsertFirst(ACount: IntegerRAL);

    { Items held; a larger value adds nil items at the end, a smaller one
      drops the last ones (not freed) }
    property Count: IntegerRAL read FCount write SetCount;
    /// Item AIndex, from the first.
    property Items[AIndex: IntegerRAL]: TObject read GetItem write SetItem; default;
  end;

  { Session state of a client in the broker: subscriptions, messages in flight
    and queued, QoS 2 received and not released, the will. Lives across
    connections until its expiry }
  TRALMQTTBrokerSession = class
  private
    { An extension holds the session, from AttachSession to DetachSession: a
      takeover leaves it to the extension, which frees it }
    FAttached: boolean;
    /// Broker of the session.
    FBroker: TRALMQTTBroker;
    { Restored from a journal that did not keep its user: the first user that
      resumes it owns it }
    FClaimable: boolean;
    FClientID: StringRAL;
    FConnection: TRALMQTTBrokerConnection;
    /// Tick of the disconnection; 0 while connected.
    FDisconnectedAt: Int64RAL;
    /// Session Expiry Interval, in seconds.
    FExpiry: Cardinal;
    { the client is served by an extension (MQTT-SN): every message waits in
      the queue, QoS 0 too, and FWake tells the extension }
    FExternal: boolean;
    /// Packet identifiers in use.
    FIds: TRALMQTTPacketIds;
    /// QoS 2 identifiers received and not released.
    FIncoming: TList;
    /// Messages in flight.
    FInflightCount: IntegerRAL;
    { Messages sent and not yet acknowledged, in order: the first of a list
      linked through the messages (TRALMQTTOutMessage) }
    FInflightFirst: TObject;
    { The messages in flight by packet identifier: open addressing on 2^n
      slots, so an acknowledgement finds its message in O(1) }
    FInflightIndex: TRALMQTTObjects;
    /// The last message in flight.
    FInflightLast: TObject;
    /// The journal holds a record of the session.
    FJournaled: boolean;
    /// Messages in flight sent on this connection (not Pending).
    FOnWire: IntegerRAL;
    /// The session outlives the connection (and the journal keeps it).
    FPersistent: boolean;
    /// Messages waiting to be sent.
    FQueue: TRALMQTTRing;
    /// Position of the session among the targets of the message being routed.
    FRouteIndex: IntegerRAL;
    /// Routing pass (TRALMQTTBroker's) FRouteIndex belongs to.
    FRouteMark: Cardinal;
    /// The last connection lasted under five seconds: resends start slowly.
    FShortLived: boolean;
    /// Subscriptions by filter.
    FSubscriptions: TStringList;
    { An extension's session a connection took over while the extension held
      it: out of the broker's tables (it still counts in MaxSessions), it takes
      no publication nor subscription, and DetachSession frees it }
    FTakenOver: boolean;
    { User that owns the session (TRALMQTTBrokerClient.User of the connection
      that opened it): the permissions judge it, and nobody else resumes,
      takes over or cleans the client identifier }
    FUserName: StringRAL;
    /// Protocol version of the session.
    FVersion: TRALMQTTVersion;
    /// Called when a message is queued (the MQTT-SN gateway).
    FWake: TNotifyEvent;
    /// Will of the session; nil when none.
    FWill: TRALMQTTWill;
    /// Tick the will is due (Will Delay Interval).
    FWillAt: Int64RAL;
    { QoS 1/2 messages that may be on the wire to this client now: halved
      after a connection that dropped soon, grown with each acknowledgement }
    FWindow: IntegerRAL;
  public
    /// A session of ABroker for AClientID.
    constructor Create(ABroker: TRALMQTTBroker; const AClientID: StringRAL);
    destructor Destroy; override;

    /// Client identifier.
    property ClientID: StringRAL read FClientID;
    /// The connection, nil while the client is away.
    property Connection: TRALMQTTBrokerConnection read FConnection;
    { An extension's session a connection took over: it is no longer its client's
      (the extension is woken to tell it), and DetachSession frees it }
    property TakenOver: boolean read FTakenOver;
  end;

  /// What a connection is waiting for.
  TRALMQTTBrokerPhase = (mbpTLS, mbpWebSocket, mbpConnect, mbpAuth, mbpConnected, mbpClosed);

  { One client connection, owned by one poll thread of the broker's
    TRALSocketLoop: only that thread reads and writes the channel. Others
    queue bytes in Outbox and wake the thread }
  TRALMQTTBrokerConnection = class(TRALSocketLoopConnection)
  private
    /// Topic aliases the client uses.
    FAliasIn: TRALMQTTAliasIn;
    /// Enhanced authentication exchange in progress.
    FAuthExchange: TObject;
    /// Authentication method of the CONNECT (5.0).
    FAuthMethod: StringRAL;
    /// Step of the enhanced authentication.
    FAuthStep: IntegerRAL;
    /// Broker of the connection.
    FBroker: TRALMQTTBroker;
    /// Information about the client for events and statistics.
    FClient: TRALMQTTBrokerClient;
    /// Tick a connection told to close after the flush closes anyway; 0 until then.
    FCloseAt: Int64RAL;
    /// Tick the connection was accepted.
    FConnectedAt: Int64RAL;
    /// Reason code of the DISCONNECT the client sent.
    FDisconnectReason: Byte;
    { End in FOutbox of the last message the broker wrote of its own accord (a
      PUBLISH, a PUBREL sent again): what follows it answers the client }
    FFillEnd: IntegerRAL;
    /// Splits the bytes received into packets.
    FFrames: TRALMQTTFrameReader;
    /// QoS 1/2 publishes the client may still send (Receive Maximum).
    FIncomingQuota: IntegerRAL;
    /// Keep alive, in milliseconds.
    FKeepAliveMS: Int64RAL;
    /// Tick of the last packet received.
    FLastReceived: Int64RAL;
    /// Listener it came through.
    FListener: IntegerRAL;
    /// Largest packet the client takes.
    FMaxPacket: Cardinal;
    /// Encoded packets waiting to be written.
    FOutbox: TRALMQTTWriter;
    { Messages in flight stopped at half of MaxOutboxSize: the owning thread
      sends more once the client read down to a quarter }
    FOutboxBlocked: boolean;
    /// Bytes of FOutbox already written.
    FOutHead: IntegerRAL;
    /// Guards FOutbox.
    FOutLock: TCriticalSection;
    { The answers waiting outgrew their half of MaxOutboxSize: the client sends
      without reading, and the owning thread closes it with Quota exceeded }
    FOverflow: boolean;
    /// CONNECT waiting for the enhanced authentication to end.
    FPendingConnect: TRALMQTTConnectPacket;
    { Address it counts under among the connections waiting for their CONNECT
      (MaxPendingPerAddress); empty when it does not count }
    FPendingKey: StringRAL;
    { Where the connection is: TLS, WebSocket, CONNECT, authentication, connected,
      closed. }
    FPhase: TRALMQTTBrokerPhase;
    /// The client accepts reason strings and user properties on errors.
    FProblemInfo: boolean;
    /// Receive Maximum of the client: deliveries in flight at most.
    FReceiveMax: IntegerRAL;
    /// Session of the connection.
    FSession: TRALMQTTBrokerSession;
    /// TLS of the connection; nil for plain.
    FTLS: TRALTLSChannel;
    /// The white list trusted the address at the CONNECT (ReportLogin).
    FTrusted: boolean;
    /// Protocol version of the connection.
    FVersion: TRALMQTTVersion;
    /// WebSocket of the connection; nil for plain MQTT.
    FWebSocket: TRALWebSocketChannel;
    /// The client disconnected normally: its will is discarded.
    FWillDiscard: boolean;

    /// Drops from the outbox what went out already; under FOutLock.
    procedure CompactOutbox;
    /// Bytes of the outbox not written yet.
    function OutboxPending: IntegerRAL;
    { The outbox holds half of MaxOutboxSize or more: the broker writes no more
      messages of its own (the other half is the room of the answers) }
    function OutboxFull: boolean;
    { Queues APacket; AFill: the broker's own (a PUBREL sent again), which the
      room of the answers does not limit }
    function QueuePacket(APacket: TRALMQTTPacket; AFill: boolean): boolean;
    { Queues a PUBLISH of AMessage written from its shared parts, with no
      packet object; False when the connection is gone or the packet exceeds
      the client's limit [MQTT-3.1.2-25] }
    function QueuePublish(AMessage: TRALMQTTBrokerMessage; AQoS: TRALMQTTQoS;
      ARetain: boolean; const ASubIds: array of Cardinal; APacketId: Word;
      ADup: boolean): boolean;
  protected
    /// Phase closed, and the broker told (the session goes or waits).
    procedure Closed; override;
  public
    /// A connection of ABroker on ASocket of the listener AListener.
    constructor Create(ABroker: TRALMQTTBroker; ASocket: TRALSocket; AListener: IntegerRAL);
    destructor Destroy; override;

    /// Address of the client.
    function Address: StringRAL;
    /// Writes the outbox; False when the link broke.
    function FlushOutput: boolean; override;
    { A broken packet or frame: its reason in a DISCONNECT (5.0) when
      connected, then the end after the flush [MQTT-4.13.1-1] }
    procedure HandleError(AError: Exception); override;
    /// The outbox, or the WebSocket layer, holds bytes to write.
    function HasOutput: boolean; override;
    { Queues an encoded packet to go out (any thread); False when the
      connection is gone or the packet exceeds the client's limit }
    function Queue(APacket: TRALMQTTPacket): boolean;
    { One pass: the TLS and WebSocket handshakes, the packets that arrived,
      keep alive and the CONNECT deadline }
    procedure Serve(ANow: Int64RAL); override;
    /// The broker stops: Server Shutting Down to a connected client.
    procedure Stopping; override;
  end;

  /// A hook the MQTT-SN gateway uses to plug into the broker.
  TRALMQTTBrokerExtension = class(TComponent)
  public
    /// The broker is starting (listeners opening).
    procedure BrokerStarting(ABroker: TRALMQTTBroker); virtual; abstract;
    /// The broker stopped.
    procedure BrokerStopped(ABroker: TRALMQTTBroker); virtual; abstract;
  end;

  { MQTT broker: 3.1.1 and 5.0 together, each session in the version it
    connected with. A TRALServer: link security plugins and authenticators
    to it as to any server; Port is the plain MQTT port }
  TRALMQTTBroker = class(TRALServer)
  private
    FAllowAnonymous: boolean;
    FAllowedVersions: TRALMQTTVersions;
    /// Client identifiers the broker assigned, for unique names.
    FAssignedCount: Int64RAL;
    FAuthMethods: TStrings;
    /// Module of the internal CONNECT route.
    FConnectModule: TRALModuleRoutes;
    FConnectTimeout: IntegerRAL;
    FDataFolder: StringRAL;
    /// Extensions linked (the MQTT-SN gateway).
    FExtensions: TList;
    /// Listening sockets.
    FListeners: TList;
    /// Guards sessions, subscriptions and retained messages.
    FLock: TCriticalSection;
    /// The socket loop that runs every connection.
    FLoop: TRALSocketLoop;
    FMaxConnections: IntegerRAL;
    FMaxConnectSize: Cardinal;
    FMaximumQoS: TRALMQTTQoS;
    FMaxOutboxSize: Cardinal;
    FMaxPacketSize: Cardinal;
    FMaxPendingPerAddress: IntegerRAL;
    FMaxQueuedMessages: IntegerRAL;
    FMaxRetained: IntegerRAL;
    FMaxRetainedSize: Cardinal;
    FMaxSessionExpiry: Cardinal;
    FMaxSessions: IntegerRAL;
    FMaxSessionsPerUser: IntegerRAL;
    FMaxSubscriptions: IntegerRAL;
    FMaxTopicLevels: IntegerRAL;
    FOnAuthChallenge: TRALMQTTBrokerAuthEvent;
    FOnConnect: TRALMQTTBrokerConnectEvent;
    FOnDisconnect: TRALMQTTBrokerDisconnectEvent;
    FOnMessage: TRALMQTTBrokerMessageEvent;
    FOnPublish: TRALMQTTBrokerPublishEvent;
    FOnSCRAMCredential: TRALMQTTBrokerSCRAMEvent;
    FOnSubscribe: TRALMQTTBrokerSubscribeEvent;
    FPasswordIsToken: boolean;
    { Connections waiting for their CONNECT by address (MaxPendingPerAddress),
      the count in the object; under FLock }
    FPending: TStringList;
    FPermissions: TRALMQTTPermissions;
    FQueueQoS0: boolean;
    FReceiveMaximum: Word;
    FResponseInformation: StringRAL;
    FRetainAvailable: boolean;
    /// Retained messages by the levels of their topics.
    FRetained: TRALMQTTTopicTree;
    /// Bytes of the retained messages (topics and contents), for MaxRetainedSize.
    FRetainedBytes: Int64RAL;
    /// TLS contexts replaced, freed when the broker stops.
    FRetiredContexts: TList;
    /// Routing passes so far: marks the sessions a message already targets.
    FRouteMark: Cardinal;
    /// The listeners are open.
    FRunning: boolean;
    FServerKeepAlive: Word;
    /// Sessions by client identifier.
    FSessions: TStringList;
    FSessionStore: TRALMQTTSessionStoreKind;
    FSharedSubscriptions: boolean;
    /// Shared subscription groups by share name and filter.
    FShares: TStringList;
    /// Tick the broker started.
    FStarted: Int64RAL;
    /// Counters of the statistics (RALMQTTStat* indexes).
    FStats: array[0..7] of Int64RAL;
    /// Journal of the persistent sessions and retained messages.
    FStore: TRALMQTTBrokerJournal;
    FSubscriptionIdentifiers: boolean;
    FSyncWrites: boolean;
    FSysInterval: IntegerRAL;
    FSysTopics: boolean;
    { Sessions out of FSessions that an extension still holds (FTakenOver): they
      count in MaxSessions until DetachSession frees them }
    FTakenOverCount: IntegerRAL;
    FThreadCount: IntegerRAL;
    /// TLS context of the TLS listeners.
    FTLSContext: TRALTLSContext;
    FTLSPort: IntegerRAL;
    FTopicAliasMaximum: Word;
    /// Subscriptions by topic level.
    FTree: TRALMQTTTopicTree;
    FUsers: TStrings;
    { Sessions kept per user (MaxSessionsPerUser): the user's name, the count in
      the object; under FLock }
    FUserSessions: TStringList;
    FWebSocketPath: StringRAL;
    FWebSocketPort: IntegerRAL;
    FWebSocketTLS: boolean;
    FWildcardSubscriptions: boolean;

    /// Takes a new connection of AListener into the loop.
    procedure Accepted(ASocket: TRALSocket; AListener: IntegerRAL);
    /// Files a subscription (a TRALMQTTBrokerSub) in the tree or its share group.
    procedure AttachSub(ASub: TObject);
    { Runs the plugins and authenticators on the CONNECT of AClient, filling its
      User; the CONNACK code (0 accepts) and ATrusted, the white list's verdict.
      ASourceProven False (plain UDP): no verdict is told to brute force }
    function CheckCredentials(AClient: TRALMQTTBrokerClient; APacket: TRALMQTTConnectPacket;
      AEnhanced, ASourceProven: boolean; out ATrusted: boolean): Byte;
    /// Ends AConnection: session, will, statistics, OnDisconnect.
    procedure ConnectionClosed(AConnection: TRALMQTTBrokerConnection);
    /// Handler of the internal CONNECT route: accepts what passed the plugins.
    procedure ConnectRoute(ARequest: TRALRequest; AResponse: TRALResponse);
    { Counts AConnection among the ones of its address waiting for their CONNECT;
      False, counting nothing, when MaxPendingPerAddress are waiting. Under FLock }
    function CountPending(AConnection: TRALMQTTBrokerConnection): boolean;
    /// A message read back from the journal.
    function DecodeMessage(const AData: TBytes): TRALMQTTBrokerMessage;
    /// Queues AMessage for ASession and sends what the window allows.
    procedure DeliverTo(ASession: TRALMQTTBrokerSession; AMessage: TRALMQTTBrokerMessage;
      AQoS: TRALMQTTQoS; ARetain: boolean; const ASubIds: array of Cardinal; AStore: boolean);
    /// Takes a subscription out of the tree or its share group.
    procedure DetachSub(ASub: TObject);
    /// Takes AMessage out of the retained messages, and lets it go; under FLock.
    procedure DropRetained(AMessage: TRALMQTTBrokerMessage);
    /// Lets every retained message go, the journal untouched; under FLock.
    procedure ReleaseRetained;
    { A session of AClientID for AUser, filed; nil with ACode Quota exceeded when
      MaxSessions or MaxSessionsPerUser are kept already. Under FLock }
    function NewSession(const AClientID, AUser: StringRAL; out ACode: Byte): TRALMQTTBrokerSession;
    { Whether a retained message of ATopic with ASize bytes of content fits in
      MaxRetainedMessages and MaxRetainedSize (replacing the one there); under FLock }
    function RetainedFits(const ATopic: StringRAL; ASize: IntegerRAL): boolean;
    { ASession belongs to AUser from now on, for MaxSessionsPerUser; under FLock }
    procedure SetSessionUser(ASession: TRALMQTTBrokerSession; const AUser: StringRAL);
    /// AUser owns MaxSessionsPerUser sessions already; under FLock.
    function UserFull(const AUser: StringRAL): boolean;
    /// Adds ADelta to the sessions counted for AUser; under FLock.
    procedure UserSessions(const AUser: StringRAL; ADelta: IntegerRAL);
    /// Removes every subscription of ASession.
    procedure DropSubscriptions(ASession: TRALMQTTBrokerSession);
    { Drops from a claimed session (FClaimable) what was queued or in flight
      for its former user and its new one may not read; under FLock }
    procedure DropUnreadable(ASession: TRALMQTTBrokerSession);
    /// A message as the journal keeps it: a 5.0 PUBLISH.
    function EncodeMessage(AMessage: TRALMQTTBrokerMessage): TBytes;
    /// Sends queued messages of ASession while its window allows.
    procedure FillFromQueue(ASession: TRALMQTTBrokerSession);
    /// The SCRAM credential of a user: OnSCRAMCredential, then Users.
    procedure FindSCRAMUser(const AUserName: StringRAL;
      out ACredential: TRALMQTTSCRAMCredential; out AFound: boolean);
    /// The SCRAM credential of AUserName, from Users or OnSCRAMCredential.
    function FindSCRAMUser_(const AUserName: StringRAL;
      out ACredential: TRALMQTTSCRAMCredential): boolean;
    /// Session of AClientID, or nil.
    function FindSession(const AClientID: StringRAL): TRALMQTTBrokerSession;
    /// Opens or takes the session and sends CONNACK.
    procedure FinishConnect(AConnection: TRALMQTTBrokerConnection;
      APacket: TRALMQTTConnectPacket; const AAuthData: TBytes);
    function GetSSL: TRALMQTTBrokerSSL;
    /// Takes PUBACK, PUBREC, PUBREL or PUBCOMP.
    procedure HandleAck(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTAckPacket);
    /// Takes an AUTH of the enhanced authentication.
    procedure HandleAuth(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTAuthPacket);
    /// Checks a CONNECT and starts its authentication.
    procedure HandleConnect(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTConnectPacket);
    /// Takes a DISCONNECT of the client.
    procedure HandleDisconnect(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTDisconnectPacket);
    /// Acts on a packet of AConnection.
    procedure HandlePacket(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTPacket);
    /// Takes a PUBLISH: permissions, QoS flow, routing.
    procedure HandlePublish(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTPublishPacket);
    /// Subscribes, answers SUBACK and sends the retained messages.
    procedure HandleSubscribe(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTSubscribePacket);
    /// Unsubscribes and answers UNSUBACK.
    procedure HandleUnsubscribe(AConnection: TRALMQTTBrokerConnection; APacket: TRALMQTTUnsubscribePacket);
    /// Timer work: keep alive, expiries, wills, resends, $SYS.
    procedure Housekeeping;
    { Under FLock: the messages a connection had in flight go back to the front
      of the queue, in order, for an extension that delivers from there; one
      whose PUBREC came (only its PUBREL was left) is done with }
    procedure InflightToQueue(ASession: TRALMQTTBrokerSession);
    { CheckCredentials, then OnConnect: a client the handler accepts that
      nothing proved (no authenticator identity, no Users entry, not an
      enhanced authentication) has the user name it declared as its User }
    function JudgeConnect(AClient: TRALMQTTBrokerClient; APacket: TRALMQTTConnectPacket;
      AEnhanced, ASourceProven: boolean; out ATrusted: boolean): Byte;
    /// Reads the journal into sessions and retained messages.
    procedure LoadStore;
    /// The loop's timer: Housekeeping every second.
    procedure LoopTimer(Sender: TObject);
    { A request to the internal route for the plugins, from AAddress:APort with
      AAgent as its User-Agent }
    function NewLoginRequest(const AAddress: StringRAL; APort: IntegerRAL;
      const AAgent: StringRAL): TRALRequest;
    /// A TLS context of SSL, with a child per certificate.
    function NewTLSContext: TRALTLSContext;
    /// Publishes the $SYS statistics.
    procedure PublishSys;
    /// Publishes the will of ASession.
    procedure PublishWill(ASession: TRALMQTTBrokerSession);
    /// AConnection waits for its CONNECT no more (CountPending); under FLock.
    procedure ReleasePending(AConnection: TRALMQTTBrokerConnection);
    { The outbox of AConnection drained after it stopped the messages in flight:
      sends what waits in its session's queue }
    procedure Refill(AConnection: TRALMQTTBrokerConnection);
    /// Answers a CONNACK with a refusal and closes.
    procedure RefuseConnect(AConnection: TRALMQTTBrokerConnection; AVersion: TRALMQTTVersion;
      AReasonCode: Byte; const AReason: StringRAL = '');
    { Removes ASession and its subscriptions: the session ends, and a will that
      waits for its delay is published [MQTT-3.1.2-8] }
    procedure RemoveSession(ASession: TRALMQTTBrokerSession);
    /// Sends again, in order, what ASession had in flight.
    procedure ResendInflight(ASession: TRALMQTTBrokerSession);
    /// Delivers AMessage to every matching subscription (shares included).
    procedure Route(AMessage: TRALMQTTBrokerMessage; APublisher: TRALMQTTBrokerSession);
    /// Sends a DISCONNECT (5.0) with a reason and closes.
    procedure SendDisconnect(AConnection: TRALMQTTBrokerConnection; AReasonCode: Byte;
      const AReason: StringRAL = '');
    /// Sends a PUBLISH of AMessage to ASession; False when it does not fit.
    function SendPublish(ASession: TRALMQTTBrokerSession; AMessage: TRALMQTTBrokerMessage;
      AQoS: TRALMQTTQoS; ARetain: boolean; const ASubIds: array of Cardinal;
      APacketId: Word; ADup: boolean): boolean;
    /// Sends the retained messages a new subscription matches.
    procedure SendRetained(ASession: TRALMQTTBrokerSession; const AFilter: StringRAL;
      AQoS: TRALMQTTQoS; ASubId: Cardinal);
    procedure SetAuthMethods(AValue: TStrings);
    procedure SetPermissions(AValue: TRALMQTTPermissions);
    procedure SetSSL(AValue: TRALMQTTBrokerSSL);
    procedure SetUsers(AValue: TStrings);
    /// Inside, under FLock unless said.
    procedure StartListeners;
    /// Adds ADelta to the counter AIndex.
    procedure Stat(AIndex: IntegerRAL; ADelta: Int64RAL = 1);
    /// Closes the listeners and the connections.
    procedure StopAll;
    { Under FLock: whoever holds ASession lets it go [MQTT-3.1.4-3]. A connection
      gets Session Taken Over and nothing more it sends is served; an
      extension's session leaves the broker's tables (the extension still holds
      it, DetachSession frees it) and nil is returned, else ASession }
    function TakeOver(ASession: TRALMQTTBrokerSession): TRALMQTTBrokerSession;
    /// ATopic (a name or a filter) has more levels than MaxTopicLevels.
    function TopicTooDeep(const ATopic: StringRAL): boolean;
    { Whether the user of ASession may publish or subscribe to ATopic; nil is the
      broker itself, which only the broker's own calls pass }
    function UserAllowed(ASession: TRALMQTTBrokerSession; const ATopic: StringRAL;
      AAccess: TRALMQTTAccess): boolean;
    /// UserAllowed for a topic already split (RALMQTTSplitLevels).
    function UserAllowedLevels(ASession: TRALMQTTBrokerSession; const ALevels: TRALMQTTLevels;
      ACount: IntegerRAL; AAccess: TRALMQTTAccess): boolean;
    { The connection of ASession went: its will is published now, or waits for
      its Will Delay Interval (5.0, a session that outlives the connection), so
      a new connection to the session in that time drops it [MQTT-3.1.3-9] }
    procedure WillLost(ASession: TRALMQTTBrokerSession);
  protected
    function CreateRALSSL: TRALSSL; override;
    function IPv6IsImplemented: boolean; override;
    procedure SetActive(const AValue: boolean); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Registers an extension (the MQTT-SN gateway).
    procedure AddExtension(AExtension: TRALMQTTBrokerExtension);
    { Whether a client with no session (MQTT-SN QoS -1, the REST bridge),
      judged as AUser, may access ATopic: an empty AUser is an anonymous client,
      refused unless the broker takes those (AllowAnonymous and no
      authenticator), then Permissions decide }
    function AllowedWithoutSession(const AUser, ATopic: StringRAL; AAccess: TRALMQTTAccess): boolean;
    { For an extension: a client connected some other way (MQTT-SN), as AUser
      (empty: anonymous), takes a session; returns it with ASessionPresent. Under
      the broker's rules: nil when the identifier belongs to another user's
      session, and a connection on it is taken over. Since 2.0 it takes the
      user (an extension of 1.x passes the user it proved, '' for anonymous)
      and the session is the extension's until DetachSession }
    function AttachSession(const AClientID: StringRAL; ACleanStart: boolean;
      AExpiry: Cardinal; out ASessionPresent: boolean;
      const AUser: StringRAL = ''): TRALMQTTBrokerSession; overload;
    { AttachSession, with why it gave nil in AReasonCode: Client Identifier not
      valid (another user's), Quota exceeded (MaxSessions, MaxSessionsPerUser) }
    function AttachSession(const AClientID: StringRAL; ACleanStart: boolean;
      AExpiry: Cardinal; out ASessionPresent: boolean; const AUser: StringRAL;
      out AReasonCode: Byte): TRALMQTTBrokerSession; overload;
    /// Whether AUser/AClientID may access ATopic by Permissions.
    function CheckPermission(const AUser, AClientID, ATopic: StringRAL; AAccess: TRALMQTTAccess): boolean;
    /// Removes the retained message of ATopic, or all of them with an empty ATopic.
    procedure ClearRetained(const ATopic: StringRAL = '');
    /// The identifiers of the connected clients (AConnected False: every session).
    procedure Clients(AList: TStrings; AConnected: boolean = True);
    /// Connections open now.
    function ConnectionCount: IntegerRAL;
    { For an extension: the session goes away (clean) or stays (expiry), with no
      wake callback until it is attached again }
    procedure DetachSession(ASession: TRALMQTTBrokerSession; AClean: boolean);
    { Ends the connection of AClientID with AReasonCode (5.0); False when it is not
      connected. }
    function DisconnectClient(const AClientID: StringRAL;
      AReasonCode: Byte = MQTTRC_AdministrativeAction): boolean;
    function GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean; override;
    { Hides the HTTP properties in the Object Inspector: routes, pages,
      cookies, status page and the request events mean nothing to a broker }
    function IsPropertyRelevant(const AName: StringRAL): boolean; override;
    { For an extension: judges the CONNECT of a client connected some other way
      (MQTT-SN) as a CONNECT of its own: the server's plugins and authenticators on
      the internal route, Users, AllowAnonymous, then OnConnect. AAddress:APort is
      the client, AListener its transport ('udp', 'dtls'); APacket carries the
      client identifier and, when the client sent them, user name and password.
      AEnhanced: the extension proves the user by an exchange of its own (SCRAM),
      so only the validators and OnConnect run. 0 accepts, with AUser the user
      proved (empty: anonymous); else a reason code (5.0). ATrusted is the white
      list's verdict, for ReportLogin. ASourceProven False: nothing proved the
      address (a datagram without a handshake, anyone can forge its source), so
      brute force is told no verdict and blocks no address for it }
    function LoginClient(const AAddress: StringRAL; APort: IntegerRAL;
      const AListener: StringRAL; APacket: TRALMQTTConnectPacket; AEnhanced: boolean;
      out AUser: StringRAL; out ATrusted: boolean; ASourceProven: boolean = True): Byte;
    { For an extension: a SCRAM server exchange of AMethod with the broker's users, or
      nil. }
    function NewSCRAMServer(const AMethod: StringRAL): TRALMQTTSCRAMServer;
    /// For an extension: a TLS context of the broker's certificate (ADatagram: DTLS).
    function NewServerContext(ADatagram: boolean): TRALTLSContext;
    /// Publishes as the broker itself.
    procedure Publish(const ATopic: StringRAL; const APayload: TBytes; AQoS: TRALMQTTQoS = mqQoS0;
      ARetain: boolean = False; AProperties: TRALMQTTProperties = nil); overload;
    /// Publishes a text as the broker itself.
    procedure Publish(const ATopic, APayload: StringRAL; AQoS: TRALMQTTQoS = mqQoS0;
      ARetain: boolean = False); overload;
    { For an extension: publish for a client with no session (MQTT-SN QoS -1) as
      AUser, whom Permissions judge with no client identifier. An empty AUser is an
      anonymous client, refused unless the broker takes those (AllowAnonymous and
      no authenticator); never $ topics. >= 0x80 when refused }
    function PublishAs(const AUser, ATopic: StringRAL; const APayload: TBytes;
      AQoS: TRALMQTTQoS; ARetain: boolean): Byte;
    /// For an extension: publish from ASession; >= 0x80 when refused.
    function PublishFrom(ASession: TRALMQTTBrokerSession; const ATopic: StringRAL;
      const APayload: TBytes; AQoS: TRALMQTTQoS; ARetain: boolean): Byte;
    /// Removes an extension.
    procedure RemoveExtension(AExtension: TRALMQTTBrokerExtension);
    { Tells brute force how an enhanced authentication (SCRAM) of a client of
      AAddress:APort ended, after its CONNECT was judged; ATrusted is the white
      list's verdict of that CONNECT (a trusted address is not counted) }
    procedure ReportLogin(const AAddress: StringRAL; APort: IntegerRAL;
      ATrusted, AAccepted: boolean);
    /// The retained messages whose topic matches AFilter, as topic=content lines.
    procedure Retained(const AFilter: StringRAL; AList: TStrings);
    /// A copy of the retained message of ATopic, or nil; the caller frees it.
    function RetainedMessage(const ATopic: StringRAL): TRALMQTTBrokerMessage;
    { For an extension: deliveries taken and not delivered go back to the front
      of the session's queue, in their order; AList is left empty }
    procedure ReturnQueued(ASession: TRALMQTTBrokerSession; AList: TList);
    /// True: requests are judged on the threads of the socket loop.
    function RunsOnEventLoop: boolean; override;
    /// Sessions kept (connected or not).
    function SessionCount: IntegerRAL;
    { For an extension: ASession is its client's; AWake (with the session as
      Sender) is called, under the broker's lock, when a message waits }
    procedure SetExternal(ASession: TRALMQTTBrokerSession; AWake: TNotifyEvent);
    function SetTLSCertificate(const ACertificate: TRALTLSCertificate): TRALTLSApplyResult; override;
    { Counter AIndex: 0 messages received, 1 messages sent, 2 bytes received,
      3 bytes sent, 4 connections accepted, 5 refused, 6 messages dropped }
    function Statistic(AIndex: IntegerRAL): Int64RAL;
    /// For an extension: subscribe ASession to AFilter; the granted QoS or >= 0x80.
    function SubscribeSession(ASession: TRALMQTTBrokerSession; const AFilter: StringRAL;
      AQoS: TRALMQTTQoS): Byte;
    { For an extension: takes the messages waiting for ASession, the oldest first
      and at most AMax of them (0: all), as TRALMQTTBrokerDelivery objects the
      caller frees. What stays waits under MaxQueuedMessages }
    procedure TakeQueued(ASession: TRALMQTTBrokerSession; AList: TList; AMax: IntegerRAL = 0);
    { Whether the ports this broker would open are free now, and whether its
      certificate loads, without starting it: one line per port in AReport.
      True when all are (the IDE's "Test ports") }
    function TestPorts(out AReport: StringRAL): boolean;
    function TLSProvisioning: TRALTLSProvisioning; override;
    /// For an extension: drop a subscription.
    procedure UnsubscribeSession(ASession: TRALMQTTBrokerSession; const AFilter: StringRAL);
    { The security plugins of the server about an address (lists, flood, brute
      force), AAgent its User-Agent; 0 when it may go on, else a reason code. The
      broker asks it of every connection it accepts, an extension of its clients }
    function ValidateAddress(const AAddress: StringRAL; APort: IntegerRAL;
      const AAgent: StringRAL = 'MQTT-SN'): Byte;
    { The server's address lists only (white and black list) about an address
      nothing proves, a datagram anyone can forge the source of (MQTT-SN QoS
      -1): flood, rate limit and brute force are not asked, so a forged source
      fills no counter of the address it names. 0 when it may go on, else
      Not authorized }
    function ValidateListedAddress(const AAddress: StringRAL; APort: IntegerRAL): Byte;
  published
    { Connections without user name and password are accepted. False, the
      default, as in Mosquitto 2: refused unless an authenticator, Users or
      OnConnect lets them in. Since 2.0 it also decides the clients that carry
      no credentials elsewhere: MQTT-SN 1.2 (and 2.0 without PLAIN or SCRAM),
      QoS -1 with an empty QoSMinusOneUser and the REST bridge without an HTTP
      authenticator; an anonymous client is the user '' }
    property AllowAnonymous: boolean read FAllowAnonymous write FAllowAnonymous default False;
    /// Versions accepted.
    property AllowedVersions: TRALMQTTVersions read FAllowedVersions write FAllowedVersions
      default [mv311, mv50];
    { Methods of enhanced authentication accepted (5.0): SCRAM-SHA-1,
      SCRAM-SHA-256, SCRAM-SHA-512 come ready (users from Users or
      OnSCRAMCredential); any other goes to OnAuthChallenge }
    property AuthMethods: TStrings read FAuthMethods write SetAuthMethods;
    { Milliseconds a connection has, from its accept, to be accepted by its
      CONNECT (enhanced authentication included); then it closes. 30 s by
      default, 0 for no deadline }
    property ConnectTimeout: IntegerRAL read FConnectTimeout write FConnectTimeout
      default RALMQTTDefaultConnectTimeout;
    /// Folder of the journal; empty is the application's data folder.
    property DataFolder: StringRAL read FDataFolder write FDataFolder;
    /// Connections at most; past it a CONNECT gets "Server busy".
    property MaxConnections: IntegerRAL read FMaxConnections write FMaxConnections default 10000;
    { Largest packet read before a CONNECT is accepted (the CONNECT, the AUTH of
      its exchange), in bytes: a larger one closes the connection, so nobody
      unauthenticated makes the broker hold MaxPacketSize. 256 KB by default
      (more than every field of a CONNECT at its largest), 0 for MaxPacketSize }
    property MaxConnectSize: Cardinal read FMaxConnectSize write FMaxConnectSize
      default RALMQTTDefaultMaxConnect;
    /// Highest QoS taken.
    property MaximumQoS: TRALMQTTQoS read FMaximumQoS write FMaximumQoS default mqQoS2;
    { Bytes kept encoded for one connection whose client does not read them
      (its outbox). The broker's own messages take at most half of it: past
      that a QoS 0 copy is dropped and counted (at most once, [MQTT-4.3.1-1])
      and QoS 1 and 2 messages wait in the session's queue (MaxQueuedMessages)
      until the client reads down to a quarter. The other half is the room of
      the answers (acknowledgements, PINGRESP): a client that keeps sending
      packets whose answers outgrow it gets DISCONNECT Quota exceeded (0x97;
      3.1.1 just closes) and is closed. 16 MB by default, 0 for no limit. Any
      message fits in an empty outbox, any answer when no other waits }
    property MaxOutboxSize: Cardinal read FMaxOutboxSize write FMaxOutboxSize
      default RALMQTTDefaultMaxOutbox;
    /// Largest packet taken, announced in the CONNACK.
    property MaxPacketSize: Cardinal read FMaxPacketSize write FMaxPacketSize default RALMQTTDefaultMaxPacket;
    { Connections of one address (an IPv4 address, an IPv6 /64) that may wait for
      their CONNECT at once; one more is closed when accepted, so idle sockets
      of one client cannot take every slot of MaxConnections. 256 by default, 0
      for no limit }
    property MaxPendingPerAddress: IntegerRAL read FMaxPendingPerAddress
      write FMaxPendingPerAddress default RALMQTTDefaultMaxPending;
    /// Messages kept per session while the client is away; the oldest goes.
    property MaxQueuedMessages: IntegerRAL read FMaxQueuedMessages write FMaxQueuedMessages default 1000;
    { Retained messages kept: a PUBLISH that would keep one more is refused with
      Quota exceeded (0x97; 3.1.1 closes, as for any refused PUBLISH); a will
      is delivered and not kept. 100 000 by default, 0 for no limit }
    property MaxRetainedMessages: IntegerRAL read FMaxRetained write FMaxRetained
      default RALMQTTDefaultMaxRetained;
    { Bytes of the retained messages kept (topics and contents), with the same
      rule as MaxRetainedMessages. 1 GB by default, 0 for no limit }
    property MaxRetainedSize: Cardinal read FMaxRetainedSize write FMaxRetainedSize
      default RALMQTTDefaultMaxRetainedSize;
    { Longest session expiry granted, in seconds, in the CONNECT (5.0 is told in
      the CONNACK), the DISCONNECT and to an MQTT-SN client; it also ends the
      sessions of 3.1.1 without Clean Session and of MQTT-SN 1.2, which ask for
      no end, and the sessions the journal kept with a longer one (written by an
      older version or under a higher limit). 7 days by default; 0 is what the
      client asks (forever, for those) }
    property MaxSessionExpiry: Cardinal read FMaxSessionExpiry write FMaxSessionExpiry
      default RALMQTTDefaultMaxSessionExpiry;
    { Sessions kept, connected or not: a CONNECT that needs one more is refused
      with Quota exceeded (0x97; 3.1.1: Server unavailable). 100 000 by default,
      0 for no limit }
    property MaxSessions: IntegerRAL read FMaxSessions write FMaxSessions
      default RALMQTTDefaultMaxSessions;
    { Sessions kept for one user (the one the authentication proved; anonymous
      clients are one user), with the rule of MaxSessions. 10 000 by default -
      raise it for a fleet that shares one credential -, 0 for no limit }
    property MaxSessionsPerUser: IntegerRAL read FMaxSessionsPerUser write FMaxSessionsPerUser
      default RALMQTTDefaultMaxSessionsPerUser;
    { Subscriptions kept for one session: a filter past it gets Quota exceeded
      (0x97; 3.1.1: Failure) in the SUBACK. 10 000 by default, 0 for no limit }
    property MaxSubscriptions: IntegerRAL read FMaxSubscriptions write FMaxSubscriptions
      default RALMQTTDefaultMaxSubscriptions;
    { Levels a Topic Name or Filter may have (a will, a PUBLISH, a SUBSCRIBE, the
      MQTT-SN gateway's): one with more is refused as invalid, so nobody files
      chains of thousands of levels in the trees. 256 by default, 0 for the
      protocol's limit (32 768) }
    property MaxTopicLevels: IntegerRAL read FMaxTopicLevels write FMaxTopicLevels
      default RALMQTTDefaultMaxTopicLevels;
    { Answers a step of a custom enhanced authentication; the handler sets
      AClient.User to the user it proved }
    property OnAuthChallenge: TRALMQTTBrokerAuthEvent read FOnAuthChallenge write FOnAuthChallenge;
    { Fired when a client is accepted (poll thread); a handler may refuse it
      (AReasonCode) or set AClient.User. A client it accepts that no
      authenticator, Users entry or enhanced authentication proved gets the
      declared UserName as its User: the handler vouches for that name }
    property OnConnect: TRALMQTTBrokerConnectEvent read FOnConnect write FOnConnect;
    /// Fired when a client leaves (poll thread).
    property OnDisconnect: TRALMQTTBrokerDisconnectEvent read FOnDisconnect write FOnDisconnect;
    /// Fired with each message routed (poll thread).
    property OnMessage: TRALMQTTBrokerMessageEvent read FOnMessage write FOnMessage;
    /// Decides whether a publish goes on (reason code, discard); poll thread.
    property OnPublish: TRALMQTTBrokerPublishEvent read FOnPublish write FOnPublish;
    /// Gives the SCRAM credential of a user not in Users.
    property OnSCRAMCredential: TRALMQTTBrokerSCRAMEvent read FOnSCRAMCredential write FOnSCRAMCredential;
    /// Decides the QoS granted to a subscription (poll thread).
    property OnSubscribe: TRALMQTTBrokerSubscribeEvent read FOnSubscribe write FOnSubscribe;
    { The password is a token: it goes to the authenticators as a Bearer
      instead of Basic (a JWT checked by TRALServerJWTAuth) }
    property PasswordIsToken: boolean read FPasswordIsToken write FPasswordIsToken default False;
    { Rules of who may publish and subscribe where, for the user the
      authentication proved (TRALMQTTBrokerClient.User), never the declared
      user name }
    property Permissions: TRALMQTTPermissions read FPermissions write SetPermissions;
    /// Queue QoS 0 messages for a client away too.
    property QueueQoS0: boolean read FQueueQoS0 write FQueueQoS0 default False;
    /// QoS 1 and 2 messages a client may send before acknowledgements.
    property ReceiveMaximum: Word read FReceiveMaximum write FReceiveMaximum default 100;
    { Response Information for clients that ask (5.0): '%c' is the client
      identifier. Empty sends none }
    property ResponseInformation: StringRAL read FResponseInformation write FResponseInformation;
    /// Retained messages kept.
    property RetainAvailable: boolean read FRetainAvailable write FRetainAvailable default True;
    /// Keep alive imposed on the clients, in seconds; 0 is what each asks.
    property ServerKeepAlive: Word read FServerKeepAlive write FServerKeepAlive default 0;
    /// Where sessions, queues and retained messages live.
    property SessionStore: TRALMQTTSessionStoreKind read FSessionStore write FSessionStore default mskFile;
    /// Shared subscriptions ($share/) allowed.
    property SharedSubscriptions: boolean read FSharedSubscriptions write FSharedSubscriptions default True;
    /// The TLS settings of TLSPort and WebSocketTLS.
    property SSL: TRALMQTTBrokerSSL read GetSSL write SetSSL;
    /// Subscription identifiers allowed.
    property SubscriptionIdentifiers: boolean read FSubscriptionIdentifiers write FSubscriptionIdentifiers default True;
    { A message a client publishes reaches the disk before its PUBACK (PUBREC),
      a PUBREL before its PUBCOMP, and so does the queue of a client away. The
      flush to the disk runs outside the broker's lock and serves every
      connection waiting for one (group commit). False is faster and may lose
      them in a crash }
    property SyncWrites: boolean read FSyncWrites write FSyncWrites default True;
    /// Seconds between the $SYS topics.
    property SysInterval: IntegerRAL read FSysInterval write FSysInterval default 10;
    /// Publish $SYS/broker/... statistics.
    property SysTopics: boolean read FSysTopics write FSysTopics default False;
    /// I/O threads; 0 is one per processor.
    property Threads: IntegerRAL read FThreadCount write FThreadCount default 0;
    /// Port of MQTT over TLS; 0 turns it off.
    property TLSPort: IntegerRAL read FTLSPort write FTLSPort default RALMQTTTLSPort;
    /// Topic aliases a client may use.
    property TopicAliasMaximum: Word read FTopicAliasMaximum write FTopicAliasMaximum default 10;
    { Users and passwords (name=password) checked when no authenticator is
      linked; also the SCRAM users. Names are case-sensitive, as MQTT's are
      (since 2.0: 'Alice' no longer logs in as alice) }
    property Users: TStrings read FUsers write SetUsers;
    /// Path of MQTT over WebSocket.
    property WebSocketPath: StringRAL read FWebSocketPath write FWebSocketPath;
    /// Port of MQTT over WebSocket; 0 (the default) turns it off.
    property WebSocketPort: IntegerRAL read FWebSocketPort write FWebSocketPort default 0;
    /// The WebSocket port speaks TLS (wss).
    property WebSocketTLS: boolean read FWebSocketTLS write FWebSocketTLS default False;
    /// Wildcard subscriptions allowed.
    property WildcardSubscriptions: boolean read FWildcardSubscriptions write FWildcardSubscriptions default True;
  end;

const
  /// Statistic: messages received.
  RALMQTTStatReceived = 0;
  /// Statistic: messages sent.
  RALMQTTStatSent = 1;
  /// Statistic: bytes received.
  RALMQTTStatBytesIn = 2;
  /// Statistic: bytes sent.
  RALMQTTStatBytesOut = 3;
  /// Statistic: connections accepted.
  RALMQTTStatConnects = 4;
  /// Statistic: connections refused.
  RALMQTTStatRefused = 5;
  /// Statistic: messages dropped (queue full, too large, expired).
  RALMQTTStatDropped = 6;

implementation

uses
  RALSecurity;

const
  /// Tag of the MQTT listener.
  cListenerTCP = 0;
  /// Tag of the MQTT over TLS listener.
  cListenerTLS = 1;
  /// Tag of the WebSocket listener.
  cListenerWS = 2;
  /// Tag of the WebSocket over TLS listener.
  cListenerWSS = 3;
  /// Name of each listener, for the statistics.
  cListenerNames: array[0..3] of string = ('tcp', 'tls', 'ws', 'wss');
  { Milliseconds a connection told to close after its last words waits for the
    client to read them; then it closes anyway }
  cCloseLinger = 10000;
  /// Session Expiry Interval that never expires.
  cSessionForever = $FFFFFFFF;
  /// Internal route each CONNECT runs on, for the plugins and authenticators.
  cConnectRoute = 'mqtt/connect';

type
  /// A listening socket and its kind.
  TRALMQTTListener = class
  public
    /// Listener kind (cListener*).
    Kind: IntegerRAL;
    /// Listening socket.
    Socket: TRALSocket;

    destructor Destroy; override;
  end;

  /// A subscription of a session.
  TRALMQTTBrokerSub = class
  public
    /// Topic filter, without the share prefix.
    Filter: StringRAL;        // the filter itself
    /// Messages of the same session are not delivered back.
    NoLocal: boolean;
    /// QoS granted.
    QoS: TRALMQTTQoS;
    /// Keeps the retain flag as published.
    RetainAsPublished: boolean;
    /// When retained messages are sent on subscribe.
    RetainHandling: TRALMQTTRetainHandling;
    /// Session that subscribed.
    Session: TRALMQTTBrokerSession;
    /// Share name; empty when not shared.
    ShareName: StringRAL;
    /// Subscription identifier; 0 when none.
    SubId: Cardinal;
    /// Filter as subscribed, share prefix included.
    Text: StringRAL;          // as subscribed ($share/... included)
  end;

  /// A shared subscription group: its members, served in turn.
  TRALMQTTShareGroup = class
  public
    /// Topic filter of the group.
    Filter: StringRAL;
    /// Share name and filter.
    Key: StringRAL;
    /// Subscriptions of the group.
    Members: TList;
    /// Member that gets the next message.
    Next: IntegerRAL;

    constructor Create;
    destructor Destroy; override;
  end;

  /// A message in flight to a session, or waiting in its queue.
  TRALMQTTOutMessage = class
  public
    /// Identifier in the journal; 0 when not kept.
    JournalId: Int64RAL;
    Message: TRALMQTTBrokerMessage;
    /// Next message in flight of the session.
    Next: TRALMQTTOutMessage;
    /// Packet identifier; 0 before it is sent.
    PacketId: Word;
    /// In flight before this connection, not sent again yet.
    Pending: boolean;
    /// Previous message in flight of the session.
    Prev: TRALMQTTOutMessage;
    /// QoS of the delivery.
    QoS: TRALMQTTQoS;
    /// PUBREC came and PUBREL went (QoS 2).
    Released: boolean;
    /// Retain flag of the delivery.
    Retain: boolean;
    /// Subscription identifiers sent with it.
    SubIds: array of Cardinal;

    destructor Destroy; override;
  end;

  /// The internal module whose one route the CONNECTs go through.
  TRALMQTTConnectModule = class(TRALModuleRoutes);

  /// Exchange state of a SCRAM or custom enhanced authentication.
  TRALMQTTServerAuth = class
  public
    /// SCRAM exchange of the server.
    SCRAM: TRALMQTTSCRAMServer;

    destructor Destroy; override;
  end;

{ ---- the messages in flight of a session: a list in order, indexed by id ---- }

/// Slot of APacketId in a table of ASize (2^n) slots.
function InflightSlot(APacketId: Word; ASize: IntegerRAL): IntegerRAL;
begin
  // the identifiers are handed out in turn: they spread over the slots as they are
  Result := APacketId and (ASize - 1);
end;

/// Files AOut in the index of ASession (its PacketId is not there yet).
procedure InflightIndexPut(ASession: TRALMQTTBrokerSession; AOut: TRALMQTTOutMessage);
var
  vSlot: IntegerRAL;
begin
  vSlot := InflightSlot(AOut.PacketId, Length(ASession.FInflightIndex));
  while ASession.FInflightIndex[vSlot] <> nil do
    vSlot := (vSlot + 1) and High(ASession.FInflightIndex);
  ASession.FInflightIndex[vSlot] := AOut;
end;

/// Adds AOut at the end of what ASession has in flight.
procedure InflightAdd(ASession: TRALMQTTBrokerSession; AOut: TRALMQTTOutMessage);
var
  vOld: TRALMQTTObjects;
  vInt: IntegerRAL;
begin
  // the index keeps at most half its slots full
  if (ASession.FInflightCount + 1) * 2 > Length(ASession.FInflightIndex) then
  begin
    vOld := ASession.FInflightIndex;
    ASession.FInflightIndex := nil;
    SetLength(ASession.FInflightIndex, Length(vOld) * 2 + 16 * Ord(vOld = nil));
    for vInt := 0 to High(vOld) do
      if vOld[vInt] <> nil then
        InflightIndexPut(ASession, TRALMQTTOutMessage(vOld[vInt]));
  end;
  InflightIndexPut(ASession, AOut);
  AOut.Next := nil;
  AOut.Prev := TRALMQTTOutMessage(ASession.FInflightLast);
  if AOut.Prev <> nil then
    AOut.Prev.Next := AOut
  else
    ASession.FInflightFirst := AOut;
  ASession.FInflightLast := AOut;
  Inc(ASession.FInflightCount);
  if not AOut.Pending then
    Inc(ASession.FOnWire);
end;

/// The message ASession has in flight with APacketId, or nil.
function InflightFind(ASession: TRALMQTTBrokerSession; APacketId: Word): TRALMQTTOutMessage;
var
  vSlot: IntegerRAL;
begin
  Result := nil;
  if ASession.FInflightCount = 0 then
    Exit;
  vSlot := InflightSlot(APacketId, Length(ASession.FInflightIndex));
  while ASession.FInflightIndex[vSlot] <> nil do
  begin
    if TRALMQTTOutMessage(ASession.FInflightIndex[vSlot]).PacketId = APacketId then
    begin
      Result := TRALMQTTOutMessage(ASession.FInflightIndex[vSlot]);
      Exit;
    end;
    vSlot := (vSlot + 1) and High(ASession.FInflightIndex);
  end;
end;

/// Takes AOut out of what ASession has in flight (it is not freed).
procedure InflightRemove(ASession: TRALMQTTBrokerSession; AOut: TRALMQTTOutMessage);
var
  vHole, vSlot, vHome, vMask: IntegerRAL;
  vTable: TRALMQTTObjects;
begin
  vTable := ASession.FInflightIndex;
  vMask := High(vTable);
  vHole := InflightSlot(AOut.PacketId, Length(vTable));
  while (vTable[vHole] <> nil) and (vTable[vHole] <> AOut) do
    vHole := (vHole + 1) and vMask;
  if vTable[vHole] = nil then
    Exit; // not in flight
  // linear probing: the ones after the hole that would not be found move back into it
  vTable[vHole] := nil;
  vSlot := vHole;
  repeat
    vSlot := (vSlot + 1) and vMask;
    if vTable[vSlot] = nil then
      Break;
    vHome := InflightSlot(TRALMQTTOutMessage(vTable[vSlot]).PacketId, Length(vTable));
    if ((vHole <= vSlot) and ((vHome <= vHole) or (vHome > vSlot))) or
       ((vHole > vSlot) and (vHome <= vHole) and (vHome > vSlot)) then
    begin
      vTable[vHole] := vTable[vSlot];
      vTable[vSlot] := nil;
      vHole := vSlot;
    end;
  until False;
  if AOut.Prev <> nil then
    AOut.Prev.Next := AOut.Next
  else
    ASession.FInflightFirst := AOut.Next;
  if AOut.Next <> nil then
    AOut.Next.Prev := AOut.Prev
  else
    ASession.FInflightLast := AOut.Prev;
  AOut.Next := nil;
  AOut.Prev := nil;
  Dec(ASession.FInflightCount);
  if not AOut.Pending then
    Dec(ASession.FOnWire);
end;

{ TRALMQTTRing }

procedure TRALMQTTRing.Add(AItem: TObject);
begin
  if FCount = Length(FItems) then
    Grow(FCount + 1);
  FItems[(FHead + FCount) and High(FItems)] := AItem;
  Inc(FCount);
end;

procedure TRALMQTTRing.Delete(AIndex: IntegerRAL);
var
  vInt, vMask: IntegerRAL;
begin
  if (AIndex < 0) or (AIndex >= FCount) then
    Exit;
  vMask := High(FItems);
  if AIndex < FCount div 2 then
  begin
    // the ones before it move one slot on, and the head with them
    for vInt := AIndex downto 1 do
      FItems[(FHead + vInt) and vMask] := FItems[(FHead + vInt - 1) and vMask];
    FItems[FHead] := nil;
    FHead := (FHead + 1) and vMask;
  end
  else
  begin
    for vInt := AIndex to FCount - 2 do
      FItems[(FHead + vInt) and vMask] := FItems[(FHead + vInt + 1) and vMask];
    FItems[(FHead + FCount - 1) and vMask] := nil;
  end;
  Dec(FCount);
end;

procedure TRALMQTTRing.DeleteFirst(ACount: IntegerRAL);
var
  vInt: IntegerRAL;
begin
  if ACount > FCount then
    ACount := FCount;
  if ACount <= 0 then
    Exit;
  // the slots that leave hold nil, and the head moves past them
  for vInt := 0 to ACount - 1 do
    FItems[(FHead + vInt) and High(FItems)] := nil;
  FHead := (FHead + ACount) and High(FItems);
  Dec(FCount, ACount);
end;

function TRALMQTTRing.GetItem(AIndex: IntegerRAL): TObject;
begin
  Result := FItems[(FHead + AIndex) and High(FItems)];
end;

procedure TRALMQTTRing.InsertFirst(ACount: IntegerRAL);
begin
  if ACount <= 0 then
    Exit;
  if FCount + ACount > Length(FItems) then
    Grow(FCount + ACount);
  // the slots before the head hold nil already: it moves back over them
  FHead := (FHead - ACount) and High(FItems);
  Inc(FCount, ACount);
end;

procedure TRALMQTTRing.Grow(ACapacity: IntegerRAL);
var
  vNew: TRALMQTTObjects;
  vSize, vInt: IntegerRAL;
begin
  vSize := 16;
  while vSize < ACapacity do
    vSize := vSize * 2;
  if vSize <= Length(FItems) then
    Exit;
  SetLength(vNew, vSize);
  for vInt := 0 to FCount - 1 do
    vNew[vInt] := FItems[(FHead + vInt) and High(FItems)];
  FItems := vNew;
  FHead := 0;
end;

procedure TRALMQTTRing.SetCount(AValue: IntegerRAL);
var
  vInt: IntegerRAL;
begin
  if AValue < 0 then
    AValue := 0;
  if AValue > Length(FItems) then
    Grow(AValue);
  // slots leaving or joining the list hold nil
  for vInt := AValue to FCount - 1 do
    FItems[(FHead + vInt) and High(FItems)] := nil;
  for vInt := FCount to AValue - 1 do
    FItems[(FHead + vInt) and High(FItems)] := nil;
  FCount := AValue;
end;

procedure TRALMQTTRing.SetItem(AIndex: IntegerRAL; AValue: TObject);
begin
  FItems[(FHead + AIndex) and High(FItems)] := AValue;
end;

{ TRALMQTTListener }

destructor TRALMQTTListener.Destroy;
begin
  FreeAndNil(Socket);
  inherited Destroy;
end;

{ TRALMQTTShareGroup }

constructor TRALMQTTShareGroup.Create;
begin
  inherited Create;
  Members := TList.Create;
end;

destructor TRALMQTTShareGroup.Destroy;
begin
  FreeAndNil(Members);
  inherited Destroy;
end;

{ TRALMQTTOutMessage }

destructor TRALMQTTOutMessage.Destroy;
begin
  if Message <> nil then
    Message.Release;
  inherited Destroy;
end;

{ TRALMQTTServerAuth }

destructor TRALMQTTServerAuth.Destroy;
begin
  FreeAndNil(SCRAM);
  inherited Destroy;
end;

{ TRALMQTTPermissionItem }

constructor TRALMQTTPermissionItem.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FAccess := maReadWrite;
  FAllow := True;
end;

procedure TRALMQTTPermissionItem.Assign(Source: TPersistent);
begin
  if Source is TRALMQTTPermissionItem then
  begin
    FAccess := TRALMQTTPermissionItem(Source).Access;
    FAllow := TRALMQTTPermissionItem(Source).Allow;
    FClientID := TRALMQTTPermissionItem(Source).ClientID;
    SetTopicFilter(TRALMQTTPermissionItem(Source).TopicFilter);
    FUser := TRALMQTTPermissionItem(Source).User;
  end
  else
    inherited Assign(Source);
end;

{ Whether the rule level ARule, its '%u' and '%c' read as AUser and AClientID,
  is ALevel, byte by byte and with no copy }
function RALMQTTRuleLevelIs(const ARule, ALevel, AUser, AClientID: StringRAL): boolean;
var
  vRule, vLevel, vRuleLen, vLevelLen, vLen: IntegerRAL;
  vValue: StringRAL;
begin
  Result := False;
  vRuleLen := Length(ARule);
  vLevelLen := Length(ALevel);
  vRule := 1;
  vLevel := 1;
  while vRule <= vRuleLen do
  begin
    if (ARule[vRule] = '%') and (vRule < vRuleLen) and
       ((ARule[vRule + 1] = 'u') or (ARule[vRule + 1] = 'c')) then
    begin
      if ARule[vRule + 1] = 'u' then
        vValue := AUser
      else
        vValue := AClientID;
      vLen := Length(vValue);
      if (vLevel + vLen - 1 > vLevelLen) or
         ((vLen > 0) and not CompareMem(Pointer(vValue), @ALevel[vLevel], vLen)) then
        Exit;
      Inc(vLevel, vLen);
      Inc(vRule, 2);
    end
    else
    begin
      if (vLevel > vLevelLen) or (ARule[vRule] <> ALevel[vLevel]) then
        Exit;
      Inc(vLevel);
      Inc(vRule);
    end;
  end;
  Result := vLevel > vLevelLen;
end;

function TRALMQTTPermissionItem.Covers(const ALevels: TRALMQTTLevels; ACount: IntegerRAL;
  const AUser, AClientID: StringRAL): boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  if FTopicFilter = '' then
    Exit;
  // the '$' rule: $SYS/... is not reached by a rule starting with a wildcard
  if (ALevels[0] <> '') and (ALevels[0][1] = '$') and
     ((FTopicFilter[1] = '#') or (FTopicFilter[1] = '+')) then
    Exit;
  for vInt := 0 to FLevelCount - 1 do
  begin
    // '#' takes this level and everything below it, the parent level too
    if FLevels[vInt] = '#' then
    begin
      Result := True;
      Exit;
    end;
    if vInt >= ACount then
      Exit;
    if FLevels[vInt] = '+' then
      Continue;
    if FHasUser or FHasClient then
    begin
      if not RALMQTTRuleLevelIs(FLevels[vInt], ALevels[vInt], AUser, AClientID) then
        Exit;
    end
    else if FLevels[vInt] <> ALevels[vInt] then
      Exit;
  end;
  Result := FLevelCount = ACount;
end;

procedure TRALMQTTPermissionItem.SetTopicFilter(const AValue: StringRAL);
begin
  FTopicFilter := AValue;
  // split once here: Allowed runs for every subscriber of every message
  RALMQTTSplitLevels(AValue, FLevels, FLevelCount);
  FHasUser := Pos(StringRAL('%u'), AValue) > 0;
  FHasClient := Pos(StringRAL('%c'), AValue) > 0;
end;

function TRALMQTTPermissionItem.GetDisplayName: string;
const
  cAccess: array[TRALMQTTAccess] of string = ('read', 'write', 'readwrite');
begin
  if FAllow then
    Result := 'allow '
  else
    Result := 'deny ';
  Result := Result + cAccess[FAccess] + ' ' + string(FTopicFilter);
end;

{ TRALMQTTPermissions }

function TRALMQTTPermissions.Add: TRALMQTTPermissionItem;
begin
  Result := TRALMQTTPermissionItem(inherited Add);
end;

{ Whether AValue may stand for '%u' or '%c': an empty value, or one with '+',
  '#' or '/', would not be one literal level of its own (CVE-2017-7650) }
function RALMQTTRuleValue(const AValue: StringRAL): boolean;
begin
  Result := (AValue <> '') and (not RALMQTTHasWildcard(AValue)) and
            (Pos(StringRAL('/'), AValue) = 0);
end;

function TRALMQTTPermissions.Allowed(const AUser, AClientID, ATopic: StringRAL;
  AAccess: TRALMQTTAccess): boolean;
var
  vLevels: TRALMQTTLevels;
  vCount: IntegerRAL;
begin
  if (Count = 0) or (ATopic = '') then
  begin
    Result := Count = 0;
    Exit;
  end;
  RALMQTTSplitLevels(ATopic, vLevels, vCount);
  Result := AllowedLevels(AUser, AClientID, vLevels, vCount, AAccess);
end;

function TRALMQTTPermissions.AllowedLevels(const AUser, AClientID: StringRAL;
  const ALevels: TRALMQTTLevels; ACount: IntegerRAL; AAccess: TRALMQTTAccess): boolean;
var
  vInt: IntegerRAL;
  vItem: TRALMQTTPermissionItem;
  vChecked, vUserOk, vClientOk: boolean;
begin
  Result := Count = 0;
  vChecked := False;
  vUserOk := False;
  vClientOk := False;
  for vInt := 0 to Count - 1 do
  begin
    vItem := Items[vInt];
    if (vItem.Access <> maReadWrite) and (vItem.Access <> AAccess) then
      Continue;
    if (vItem.User <> '') and (vItem.User <> '*') and (vItem.User <> AUser) then
      Continue;
    if (vItem.ClientID <> '') and (vItem.ClientID <> '*') and (vItem.ClientID <> AClientID) then
      Continue;
    // %u and %c stand for the user and the client; most rules have neither
    if vItem.FHasUser or vItem.FHasClient then
    begin
      if not vChecked then
      begin
        vUserOk := RALMQTTRuleValue(AUser);
        vClientOk := RALMQTTRuleValue(AClientID);
        vChecked := True;
      end;
      if (vItem.FHasUser and not vUserOk) or (vItem.FHasClient and not vClientOk) then
        Continue;
    end;
    { a Topic Name is matched by the rule; a subscription filter is covered
      when it is something the rule matches (the rule itself included) }
    if vItem.Covers(ALevels, ACount, AUser, AClientID) then
    begin
      Result := vItem.Allow;
      Exit;
    end;
  end;
end;

function TRALMQTTPermissions.GetItem(AIndex: IntegerRAL): TRALMQTTPermissionItem;
begin
  Result := TRALMQTTPermissionItem(inherited Items[AIndex]);
end;

{ TRALMQTTBrokerSSL }

constructor TRALMQTTBrokerSSL.Create;
begin
  inherited Create;
  FALPN := 'mqtt';
  FMinVersion := mtv12;
end;

procedure TRALMQTTBrokerSSL.AssignTo(Dest: TPersistent);
begin
  inherited AssignTo(Dest);
  if Dest is TRALMQTTBrokerSSL then
  begin
    TRALMQTTBrokerSSL(Dest).FALPN := FALPN;
    TRALMQTTBrokerSSL(Dest).FCAFile := FCAFile;
    TRALMQTTBrokerSSL(Dest).FCertFile := FCertFile;
    TRALMQTTBrokerSSL(Dest).FCertPEM := FCertPEM;
    TRALMQTTBrokerSSL(Dest).FKeyFile := FKeyFile;
    TRALMQTTBrokerSSL(Dest).FKeyPassword := FKeyPassword;
    TRALMQTTBrokerSSL(Dest).FKeyPEM := FKeyPEM;
    TRALMQTTBrokerSSL(Dest).FMinVersion := FMinVersion;
    TRALMQTTBrokerSSL(Dest).FGroups := FGroups;
    TRALMQTTBrokerSSL(Dest).FRequireClientCert := FRequireClientCert;
  end;
end;

{ TRALMQTTBrokerClient }

constructor TRALMQTTBrokerClient.Create;
begin
  inherited Create;
  FProperties := TRALMQTTProperties.Create;
end;

destructor TRALMQTTBrokerClient.Destroy;
begin
  FreeAndNil(FProperties);
  inherited Destroy;
end;

{ TRALMQTTBrokerMessage }

constructor TRALMQTTBrokerMessage.Create;
begin
  inherited Create;
  FProperties := TRALMQTTProperties.Create;
  FRefCount := 1;
  FReceived := RALMQTTNow;
end;

destructor TRALMQTTBrokerMessage.Destroy;
begin
  FreeAndNil(FProperties);
  inherited Destroy;
end;

procedure TRALMQTTBrokerMessage.AddRef;
begin
  RALAtomicInc(FRefCount);
end;

function TRALMQTTBrokerMessage.AsString: StringRAL;
begin
  Result := RALMQTTText(FPayload);
end;

function TRALMQTTBrokerMessage.Expired: boolean;
begin
  Result := (FExpiresAt > 0) and (RALMQTTNow >= FExpiresAt);
end;

function TRALMQTTBrokerMessage.ExpiryLeft: Cardinal;
var
  vLeft: Int64RAL;
begin
  vLeft := (FExpiresAt - RALMQTTNow + 999) div 1000;
  if vLeft < 1 then
    vLeft := 1;
  Result := Cardinal(vLeft);
end;

procedure TRALMQTTBrokerMessage.PrepareWire;
var
  vWriter: TRALMQTTWriter;
  vProps: TRALMQTTProperties;
  vSkip: IntegerRAL;
begin
  if FWireReady then
    Exit;
  vWriter := TRALMQTTWriter.Create;
  try
    vWriter.WriteString(FTopic);
    FWireTopic := vWriter.ToBytes;
    vProps := TRALMQTTProperties.Create;
    try
      // the properties go unaltered [MQTT-3.3.2-4, 15..20]; the two that change go
      // per copy
      vProps.Assign(FProperties);
      vProps.Remove(MQTTP_TopicAlias);
      vProps.Remove(MQTTP_MessageExpiry);
      vProps.ClearSubscriptionIds;
      vWriter.Clear;
      vProps.Encode(vWriter);
    finally
      vProps.Free;
    end;
    // past the Variable Byte Integer of the length
    vSkip := 1;
    while (vWriter.Buffer[vSkip - 1] and $80) <> 0 do
      Inc(vSkip);
    SetLength(FWireProps, vWriter.Size - vSkip);
    if vWriter.Size > vSkip then
      Move(vWriter.Buffer[vSkip], FWireProps[0], vWriter.Size - vSkip);
  finally
    vWriter.Free;
  end;
  FWireReady := True;
end;

procedure TRALMQTTBrokerMessage.Release;
begin
  if RALAtomicDec(FRefCount) = 0 then
    Free;
end;

procedure TRALMQTTBrokerMessage.SetTopic(const AValue: StringRAL);
begin
  FTopic := AValue;
  FWireReady := False;
end;

{ TRALMQTTBrokerSession }

constructor TRALMQTTBrokerSession.Create(ABroker: TRALMQTTBroker; const AClientID: StringRAL);
begin
  inherited Create;
  FBroker := ABroker;
  FClientID := AClientID;
  FIds := TRALMQTTPacketIds.Create;
  FIncoming := TList.Create;
  FQueue := TRALMQTTRing.Create;
  FSubscriptions := TRALMQTTStringList.Create;
end;

destructor TRALMQTTBrokerSession.Destroy;
var
  vInt: IntegerRAL;
  vOut, vNext: TRALMQTTOutMessage;
begin
  vOut := TRALMQTTOutMessage(FInflightFirst);
  while vOut <> nil do
  begin
    vNext := vOut.Next;
    vOut.Free;
    vOut := vNext;
  end;
  for vInt := 0 to FQueue.Count - 1 do
    FQueue[vInt].Free;
  for vInt := 0 to FSubscriptions.Count - 1 do
    FSubscriptions.Objects[vInt].Free;
  FreeAndNil(FSubscriptions);
  FreeAndNil(FQueue);
  FreeAndNil(FIncoming);
  FreeAndNil(FIds);
  FreeAndNil(FWill);
  inherited Destroy;
end;

{ TRALMQTTBrokerConnection }

constructor TRALMQTTBrokerConnection.Create(ABroker: TRALMQTTBroker;
  ASocket: TRALSocket; AListener: IntegerRAL);
var
  vLimit: Cardinal;
begin
  inherited Create;
  FBroker := ABroker;
  FSocket := ASocket;
  FListener := AListener;
  FChannel := TRALSocketChannel.Create(ASocket);
  FFrames := TRALMQTTFrameReader.Create;
  // until a CONNECT is accepted, MaxConnectSize (FinishConnect lifts it)
  vLimit := ABroker.FMaxPacketSize;
  if (ABroker.FMaxConnectSize > 0) and ((vLimit = 0) or (ABroker.FMaxConnectSize < vLimit)) then
    vLimit := ABroker.FMaxConnectSize;
  FFrames.MaxPacketSize := vLimit;
  FOutbox := TRALMQTTWriter.Create;
  FOutLock := TCriticalSection.Create;
  FAliasIn := TRALMQTTAliasIn.Create;
  FClient := TRALMQTTBrokerClient.Create;
  FClient.FAddress := ASocket.PeerAddress;
  FClient.FPort := ASocket.PeerPort;
  FClient.FListener := StringRAL(cListenerNames[AListener]);
  FLastReceived := RALMQTTNow;
  FConnectedAt := FLastReceived;
  FProblemInfo := True;
  FReceiveMax := 65535;
  if AListener in [cListenerTLS, cListenerWSS] then
  begin
    FTLS := TRALTLSChannel.Create(FChannel, ABroker.FTLSContext);
    FChannel := FTLS;
    FPhase := mbpTLS;
  end
  else if AListener = cListenerWS then
    FPhase := mbpWebSocket
  else
    FPhase := mbpConnect;
  if AListener in [cListenerWS, cListenerWSS] then
  begin
    FWebSocket := TRALWebSocketChannel.Create(FChannel, mwrServer);
    FWebSocket.Protocol := RALMQTTWSProtocol;
    FWebSocket.MaxFrame := vLimit;
    FChannel := FWebSocket;
  end;
end;

destructor TRALMQTTBrokerConnection.Destroy;
begin
  FreeAndNil(FChannel); // the stack frees down to the socket
  FreeAndNil(FFrames);
  FreeAndNil(FOutbox);
  FreeAndNil(FOutLock);
  FreeAndNil(FAliasIn);
  FreeAndNil(FClient);
  FreeAndNil(FPendingConnect);
  FreeAndNil(FAuthExchange);
  inherited Destroy;
end;

function TRALMQTTBrokerConnection.Address: StringRAL;
begin
  Result := FClient.Address;
end;

function TRALMQTTBrokerConnection.Queue(APacket: TRALMQTTPacket): boolean;
begin
  Result := QueuePacket(APacket, False);
end;

function TRALMQTTBrokerConnection.QueuePacket(APacket: TRALMQTTPacket; AFill: boolean): boolean;
var
  vWriter: TRALMQTTWriter;
  vAnswers: IntegerRAL;
begin
  Result := False;
  if FPhase = mbpClosed then
    Exit;
  vWriter := TRALMQTTWriter.Create;
  try
    // the client's limit [MQTT-3.1.2-24]: optional parts go first, a PUBLISH that does
    // not fit is dropped
    if not APacket.EncodeTo(vWriter, FVersion, FMaxPacket) then
      Exit;
    FOutLock.Acquire;
    try
      CompactOutbox;
      { the answers waiting are what follows the broker's last message: past
        their half of MaxOutboxSize the client asks without reading, and the
        connection ends (Serve). One answer alone always fits, and so does the
        last DISCONNECT }
      vAnswers := FOutbox.Size - FFillEnd;
      if (not AFill) and (FBroker.FMaxOutboxSize > 0) and (vAnswers > 0) and
         (Int64RAL(vAnswers) + vWriter.Size >
          Int64RAL(FBroker.FMaxOutboxSize - FBroker.FMaxOutboxSize div 2)) and
         not (APacket is TRALMQTTDisconnectPacket) then
        FOverflow := True
      else
      begin
        FOutbox.WriteRaw(vWriter.Buffer[0], vWriter.Size);
        if AFill then
          FFillEnd := FOutbox.Size;
        Result := True;
      end;
    finally
      FOutLock.Release;
    end;
    if Result then
      FBroker.Stat(RALMQTTStatBytesOut, vWriter.Size);
  finally
    vWriter.Free;
  end;
  Wake;
end;

function TRALMQTTBrokerConnection.OutboxPending: IntegerRAL;
begin
  FOutLock.Acquire;
  try
    Result := FOutbox.Size - FOutHead;
  finally
    FOutLock.Release;
  end;
end;

function TRALMQTTBrokerConnection.OutboxFull: boolean;
var
  vPending: IntegerRAL;
begin
  // any message fits an empty outbox
  Result := FBroker.FMaxOutboxSize > 0;
  if Result then
  begin
    vPending := OutboxPending;
    Result := (vPending > 0) and (Cardinal(vPending) >= FBroker.FMaxOutboxSize div 2);
  end;
end;

function TRALMQTTBrokerConnection.QueuePublish(AMessage: TRALMQTTBrokerMessage;
  AQoS: TRALMQTTQoS; ARetain: boolean; const ASubIds: array of Cardinal;
  APacketId: Word; ADup: boolean): boolean;
var
  vBody, vProps, vSize, vInt: IntegerRAL;
  vExpiry: Cardinal;
  vFlags: Byte;
begin
  Result := False;
  if FPhase = mbpClosed then
    Exit;
  AMessage.PrepareWire;
  vBody := Length(AMessage.FWireTopic) + Length(AMessage.FPayload);
  if AQoS > mqQoS0 then
    Inc(vBody, 2);
  vProps := 0;
  vExpiry := 0;
  if FVersion = mv50 then
  begin
    vProps := Length(AMessage.FWireProps);
    if AMessage.FExpiresAt > 0 then
    begin
      vExpiry := AMessage.ExpiryLeft; // [MQTT-3.3.2-6]
      Inc(vProps, 5);
    end;
    for vInt := 0 to High(ASubIds) do
      Inc(vProps, 1 + RALMQTTVarIntSize(ASubIds[vInt]));
    Inc(vBody, RALMQTTVarIntSize(vProps) + vProps);
  end;
  vSize := 1 + RALMQTTVarIntSize(vBody) + vBody;
  if (FMaxPacket > 0) and (Cardinal(vSize) > FMaxPacket) then
    Exit;
  vFlags := (Ord(mptPUBLISH) shl 4) or (Ord(AQoS) shl 1);
  if ADup and (AQoS > mqQoS0) then // [MQTT-3.3.1-2]
    vFlags := vFlags or $08;
  if ARetain then
    vFlags := vFlags or $01;
  FOutLock.Acquire;
  try
    CompactOutbox;
    { a QoS 0 copy past half of MaxOutboxSize is dropped [MQTT-4.3.1-1], the
      other half is the room of the answers; QoS 1 and 2 wait in the queue
      (FillFromQueue stops there too) }
    if (AQoS = mqQoS0) and (FBroker.FMaxOutboxSize > 0) and (FOutbox.Size > 0) and
       (Int64RAL(FOutbox.Size) + vSize > Int64RAL(FBroker.FMaxOutboxSize div 2)) then
      Exit;
    FOutbox.WriteByte(vFlags);
    FOutbox.WriteVarInt(vBody);
    FOutbox.WriteRaw(AMessage.FWireTopic[0], Length(AMessage.FWireTopic));
    if AQoS > mqQoS0 then
      FOutbox.WriteWord(APacketId);
    if FVersion = mv50 then
    begin
      FOutbox.WriteVarInt(vProps);
      if AMessage.FWireProps <> nil then
        FOutbox.WriteRaw(AMessage.FWireProps[0], Length(AMessage.FWireProps));
      if AMessage.FExpiresAt > 0 then
      begin
        FOutbox.WriteByte(MQTTP_MessageExpiry);
        FOutbox.WriteCardinal(vExpiry);
      end;
      for vInt := 0 to High(ASubIds) do
      begin
        FOutbox.WriteByte(MQTTP_SubscriptionId);
        FOutbox.WriteVarInt(ASubIds[vInt]);
      end;
    end;
    if AMessage.FPayload <> nil then
      FOutbox.WriteRaw(AMessage.FPayload[0], Length(AMessage.FPayload));
    FFillEnd := FOutbox.Size;
  finally
    FOutLock.Release;
  end;
  FBroker.Stat(RALMQTTStatBytesOut, vSize);
  Result := True;
  Wake;
end;

procedure TRALMQTTBrokerConnection.CompactOutbox;
begin
  // what went out leaves the buffer before it grows
  if FOutHead > 0 then
  begin
    FOutbox.Consume(FOutHead);
    Dec(FFillEnd, FOutHead);
    if FFillEnd < 0 then
      FFillEnd := 0;
    FOutHead := 0;
  end;
end;

{ TRALMQTTBrokerConnection: the loop's side }

procedure TRALMQTTBrokerConnection.Closed;
begin
  FPhase := mbpClosed;
  FBroker.ConnectionClosed(Self);
end;

function TRALMQTTBrokerConnection.FlushOutput: boolean;
var
  vSent: IntegerRAL;
begin
  Result := True;
  FOutLock.Acquire;
  try
    while FOutHead < FOutbox.Size do
    begin
      vSent := FChannel.Write(FOutbox.Buffer[FOutHead], FOutbox.Size - FOutHead);
      if vSent <= 0 then
        Break;
      Inc(FOutHead, vSent);
    end;
    if FOutHead >= FOutbox.Size then
    begin
      FOutbox.Clear;
      FOutHead := 0;
      FFillEnd := 0;
    end;
    FChannel.Flush;
  except
    Result := False;
  end;
  FOutLock.Release;
end;

procedure TRALMQTTBrokerConnection.HandleError(AError: Exception);
begin
  if AError is ERALWebSocketError then
  begin
    // a broken frame is a broken packet: Malformed Packet, or Packet Too Large
    if (FPhase = mbpConnected) and (ERALWebSocketError(AError).CloseCode <> 0) then
    begin
      if ERALWebSocketError(AError).CloseCode = RALWSCloseTooBig then
        FBroker.SendDisconnect(Self, MQTTRC_PacketTooLarge, StringRAL(AError.Message))
      else
        FBroker.SendDisconnect(Self, MQTTRC_MalformedPacket, StringRAL(AError.Message));
    end;
    CloseAfterFlush := True;
  end
  else if AError is ERALSocketError then
    CloseAfterFlush := True
  else if AError is ERALMQTTError then
  begin
    // a broken packet: the reason in a DISCONNECT (5.0), then the end [MQTT-4.13.1-1]
    if (FPhase = mbpConnected) and (AError is ERALMQTTProtocolError) then
      FBroker.SendDisconnect(Self, ERALMQTTError(AError).ReasonCode, StringRAL(AError.Message));
    CloseAfterFlush := True;
  end
  else
    Close;
end;

function TRALMQTTBrokerConnection.HasOutput: boolean;
begin
  FOutLock.Acquire;
  try
    Result := (FOutHead < FOutbox.Size);
  finally
    FOutLock.Release;
  end;
  if (not Result) and (FWebSocket <> nil) then
    Result := FWebSocket.HasPendingWrite;
end;

procedure TRALMQTTBrokerConnection.Serve(ANow: Int64RAL);
var
  vBuffer: array[0..16383] of Byte;
  vRes, vLen: IntegerRAL;
  vData: Pointer;
  vPacket: TRALMQTTPacket;
  vDone: boolean;
  vLevel: Byte;
begin
  // a client that sends without reading what it is answered: Quota exceeded, the end
  if FOverflow and not CloseAfterFlush then
  begin
    FBroker.SendDisconnect(Self, MQTTRC_QuotaExceeded, StringRAL(emMQTTOutboxFull));
    CloseAfterFlush := True;
  end;
  // last words the client does not read in cCloseLinger do not hold the connection
  if CloseAfterFlush then
  begin
    if FCloseAt = 0 then
      FCloseAt := ANow + cCloseLinger
    else if ANow >= FCloseAt then
    begin
      Close;
      Exit;
    end;
  end;
  // the client read down to a quarter: the messages in flight go on
  if FOutboxBlocked and
     (Int64RAL(OutboxPending) <= Int64RAL(FBroker.FMaxOutboxSize div 4)) then
  begin
    FOutboxBlocked := False;
    FBroker.Refill(Self);
  end;
  // handshakes that advance a step at a time
  if FPhase = mbpTLS then
  begin
    if FTLS.HandshakeStep then
    begin
      if FWebSocket <> nil then
        FPhase := mbpWebSocket
      else
        FPhase := mbpConnect;
    end
    else if ANow - FConnectedAt > 10000 then
      Close;
  end;
  if FPhase = mbpWebSocket then
  begin
    if FWebSocket.ServerHandshakeStep(FBroker.WebSocketPath) then
      FPhase := mbpConnect
    else if ANow - FConnectedAt > 10000 then
      Close;
  end;
  { a connection closing (its outbox, a refused CONNECT or AUTH [MQTT-3.1.4-6], a
    DISCONNECT, a takeover) serves nothing more it sends }
  if (FPhase in [mbpConnect, mbpAuth, mbpConnected]) and not (FOverflow or CloseAfterFlush) then
  begin
    // read what is there, then serve every whole packet
    vDone := False;
    repeat
      vRes := FChannel.Read(vBuffer, SizeOf(vBuffer));
      if vRes > 0 then
      begin
        FFrames.Feed(vBuffer, vRes);
        FBroker.Stat(RALMQTTStatBytesIn, vRes);
      end
      else if vRes = 0 then
        vDone := True;
    until vRes <= 0;
    while (FPhase <> mbpClosed) and not (FOverflow or CloseAfterFlush) and
          FFrames.Next(vData, vLen) do
    begin
      FLastReceived := ANow;
      if FPhase = mbpConnect then
      begin
        // the first packet must be a CONNECT [MQTT-3.1.0-1]
        if (PByte(vData)^ shr 4) <> Ord(mptCONNECT) then
        begin
          Close;
          Break;
        end;
        try
          vPacket := TRALMQTTPacket.Decode(vData, vLen, mv50);
        except
          on e: ERALMQTTError do
          begin
            vLevel := RALMQTTPeekConnectLevel(vData, vLen);
            if vLevel = 5 then
              FBroker.RefuseConnect(Self, mv50, e.ReasonCode, StringRAL(e.Message))
            else if e.ReasonCode = MQTTRC_UnsupportedVersion then
              FBroker.RefuseConnect(Self, mv311, e.ReasonCode)
            else
              CloseAfterFlush := True;
            Break;
          end;
        end;
      end
      else
        vPacket := TRALMQTTPacket.Decode(vData, vLen, FVersion);
      try
        FBroker.HandlePacket(Self, vPacket);
      finally
        vPacket.Free;
      end;
    end;
    if vDone then
      Close;
  end;
  // keep alive: 1.5 times without a packet [MQTT-3.1.2-22]
  if (FPhase = mbpConnected) and (FKeepAliveMS > 0) and
     (ANow - FLastReceived > (FKeepAliveMS * 3) div 2) then
  begin
    FBroker.SendDisconnect(Self, MQTTRC_KeepAliveTimeout);
    CloseAfterFlush := True;
  end;
  // a connection that never sends its CONNECT does not hold a slot forever
  if (FPhase in [mbpConnect, mbpAuth]) and (FBroker.FConnectTimeout > 0) and
     (ANow - FConnectedAt > FBroker.FConnectTimeout) then
    Close;
end;

procedure TRALMQTTBrokerConnection.Stopping;
begin
  // stopping: every connection closes, as a network failure would
  if FPhase = mbpConnected then
  begin
    FBroker.SendDisconnect(Self, MQTTRC_ServerShuttingDown);
    FlushOutput;
  end;
end;

{ TRALMQTTBroker }

constructor TRALMQTTBroker.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  Port := RALMQTTPort;
  SetEngine('MQTT ' + StringRAL(RALVERSION));
  FAllowedVersions := [mv311, mv50];
  FAuthMethods := TStringList.Create;
  FConnectTimeout := RALMQTTDefaultConnectTimeout;
  FMaxConnections := 10000;
  FMaxConnectSize := RALMQTTDefaultMaxConnect;
  FMaxOutboxSize := RALMQTTDefaultMaxOutbox;
  FMaxPacketSize := RALMQTTDefaultMaxPacket;
  FMaxPendingPerAddress := RALMQTTDefaultMaxPending;
  FMaxQueuedMessages := 1000;
  FMaxRetained := RALMQTTDefaultMaxRetained;
  FMaxRetainedSize := RALMQTTDefaultMaxRetainedSize;
  FMaxSessionExpiry := RALMQTTDefaultMaxSessionExpiry;
  FMaxSessions := RALMQTTDefaultMaxSessions;
  FMaxSessionsPerUser := RALMQTTDefaultMaxSessionsPerUser;
  FMaxSubscriptions := RALMQTTDefaultMaxSubscriptions;
  FMaxTopicLevels := RALMQTTDefaultMaxTopicLevels;
  FMaximumQoS := mqQoS2;
  FPermissions := TRALMQTTPermissions.Create(Self, TRALMQTTPermissionItem);
  FReceiveMaximum := 100;
  FRetainAvailable := True;
  FSessionStore := mskFile;
  FSharedSubscriptions := True;
  FSubscriptionIdentifiers := True;
  FSyncWrites := True;
  FSysInterval := 10;
  FTLSPort := RALMQTTTLSPort;
  FTopicAliasMaximum := 10;
  FUsers := TStringList.Create;
  // user names are case-sensitive, as the permissions that judge them are
  TStringList(FUsers).CaseSensitive := True;
  FWebSocketPath := RALMQTTWSPath;
  FWildcardSubscriptions := True;
  FLock := TCriticalSection.Create;
  FListeners := TList.Create;
  FExtensions := TList.Create;
  FRetiredContexts := TList.Create;
  FSessions := TRALMQTTStringList.Create;
  FRetained := TRALMQTTTopicTree.Create;
  FUserSessions := TRALMQTTStringList.Create;
  FShares := TRALMQTTStringList.Create;
  FPending := TRALMQTTStringList.Create;
  FTree := TRALMQTTTopicTree.Create;
  { the internal route every CONNECT goes through: the plugins and the
    authenticators of the server see it as a request (D13) }
  FConnectModule := TRALMQTTConnectModule.Create(nil);
  FConnectModule.CreateRoute(cConnectRoute, {$IFDEF FPC}@{$ENDIF}ConnectRoute);
  FConnectModule.Server := Self;
end;

destructor TRALMQTTBroker.Destroy;
var
  vInt: IntegerRAL;
begin
  if FRunning then
    StopAll;
  FConnectModule.Server := nil;
  FreeAndNil(FConnectModule);
  for vInt := 0 to FSessions.Count - 1 do
    FSessions.Objects[vInt].Free;
  FreeAndNil(FSessions);
  ReleaseRetained;
  FreeAndNil(FRetained);
  FreeAndNil(FUserSessions);
  for vInt := 0 to FShares.Count - 1 do
    FShares.Objects[vInt].Free;
  FreeAndNil(FShares);
  FreeAndNil(FPending);
  FreeAndNil(FTree);
  FreeAndNil(FStore);
  for vInt := 0 to FRetiredContexts.Count - 1 do
    TObject(FRetiredContexts[vInt]).Free;
  FreeAndNil(FRetiredContexts);
  FreeAndNil(FTLSContext);
  FreeAndNil(FExtensions);
  FreeAndNil(FListeners);
  FreeAndNil(FLock);
  FreeAndNil(FUsers);
  FreeAndNil(FPermissions);
  FreeAndNil(FAuthMethods);
  inherited Destroy;
end;

function TRALMQTTBroker.CreateRALSSL: TRALSSL;
begin
  Result := TRALMQTTBrokerSSL.Create;
end;

function TRALMQTTBroker.GetSSL: TRALMQTTBrokerSSL;
begin
  Result := TRALMQTTBrokerSSL(GetDefaultSSL);
end;

procedure TRALMQTTBroker.SetSSL(AValue: TRALMQTTBrokerSSL);
begin
  GetDefaultSSL.Assign(AValue);
end;

function TRALMQTTBroker.IPv6IsImplemented: boolean;
begin
  Result := True;
end;

function TRALMQTTBroker.IsPropertyRelevant(const AName: StringRAL): boolean;
begin
  Result := not (RALSameName(AName, 'Routes') or RALSameName(AName, 'ResponsePages') or
    RALSameName(AName, 'CookieLife') or RALSameName(AName, 'ServerStatus') or
    RALSameName(AName, 'ShowServerStatus') or RALSameName(AName, 'SessionTimeout') or
    RALSameName(AName, 'OnRequest') or RALSameName(AName, 'OnResponse') or
    RALSameName(AName, 'StreamKeepAlive') or RALSameName(AName, 'StreamMaxPending') or
    RALSameName(AName, 'StreamSendTimeout') or RALSameName(AName, 'OnStreamClosed'));
  if Result then
    Result := inherited IsPropertyRelevant(AName);
end;

procedure TRALMQTTBroker.SetAuthMethods(AValue: TStrings);
begin
  FAuthMethods.Assign(AValue);
end;

procedure TRALMQTTBroker.SetPermissions(AValue: TRALMQTTPermissions);
begin
  FPermissions.Assign(AValue);
end;

procedure TRALMQTTBroker.SetUsers(AValue: TStrings);
begin
  FUsers.Assign(AValue);
  // whatever the source's CaseSensitive, user names stay case-sensitive
  TStringList(FUsers).CaseSensitive := True;
end;

procedure TRALMQTTBroker.Stat(AIndex: IntegerRAL; ADelta: Int64RAL);
begin
  RALAtomicInc(FStats[AIndex], ADelta);
end;

function TRALMQTTBroker.Statistic(AIndex: IntegerRAL): Int64RAL;
begin
  Result := FStats[AIndex];
end;

function TRALMQTTBroker.TLSProvisioning: TRALTLSProvisioning;
begin
  Result := tpPEMFiles;
end;

function TRALMQTTBroker.GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean;
begin
  RALClearTLSCertificate(ACertificate);
  ACertificate.CertificateFile := SSL.CertFile;
  ACertificate.PrivateKeyFile := SSL.KeyFile;
  ACertificate.PrivateKeyPassword := SSL.KeyPassword;
  ACertificate.CertificatePEM := SSL.CertPEM;
  ACertificate.PrivateKeyPEM := SSL.KeyPEM;
  Result := (SSL.CertFile <> '') or (SSL.CertPEM <> '');
end;

function TRALMQTTBroker.SetTLSCertificate(
  const ACertificate: TRALTLSCertificate): TRALTLSApplyResult;
var
  vNew: TRALTLSContext;
begin
  SSL.CertFile := ACertificate.CertificateFile;
  SSL.KeyFile := ACertificate.PrivateKeyFile;
  SSL.KeyPassword := ACertificate.PrivateKeyPassword;
  SSL.CertPEM := ACertificate.CertificatePEM;
  SSL.KeyPEM := ACertificate.PrivateKeyPEM;
  SSL.Enabled := True;
  Result := tarApplied;
  if not FRunning then
    Exit;
  if (FTLSPort = 0) and not FWebSocketTLS then
  begin
    Result := tarRestartNeeded;
    Exit;
  end;
  if FTLSContext = nil then
  begin
    // the listeners opened without TLS
    Result := tarRestartNeeded;
    Exit;
  end;
  { a context for the connections to come; the replaced one serves the open ones
    until the broker stops }
  vNew := NewTLSContext;
  FLock.Acquire;
  try
    FRetiredContexts.Add(FTLSContext);
    FTLSContext := vNew;
  finally
    FLock.Release;
  end;
end;

function TRALMQTTBroker.NewTLSContext: TRALTLSContext;
begin
  if Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled then
    Result := TRALTLSContext(TLSLayer.CreateNativeContext(SSL.ALPN))
  else
    Result := TRALTLSContext.Create(mtrServer);
  try
    if Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled then
    begin
      { the plugin gave the certificate, version, groups and ALPN }
      if SSL.RequireClientCert then
        Result.RequestClientCertificate(True, SSL.CAFile);
      Exit;
    end;
    Result.SetMinVersion(SSL.MinVersion);
    Result.Groups := SSL.Groups;
    Result.ALPN := SSL.ALPN;
    if SSL.CertPEM <> '' then
      Result.UseCertificatePEM(SSL.CertPEM, SSL.KeyPEM)
    else
      Result.UseCertificateFiles(SSL.CertFile, SSL.KeyFile, SSL.KeyPassword);
    if SSL.RequireClientCert then
      Result.RequestClientCertificate(True, SSL.CAFile);
  except
    Result.Free;
    raise;
  end;
end;

procedure TRALMQTTBroker.SetActive(const AValue: boolean);
begin
  if AValue = Active then
    Exit;
  if csDesigning in ComponentState then
  begin
    // the IDE never listens: only the "test ports" verb opens a socket
    inherited SetActive(AValue);
    Exit;
  end;
  if AValue then
  begin
    // plugins and modules first: RALSelfSigned sets the certificate here
    inherited SetActive(True);
    { TLS is the TLS plugin's alone: the SSL properties of the server are not read }
    SSL.Enabled := Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled;
    try
      StartListeners;
    except
      StopAll;
      inherited SetActive(False);
      raise;
    end;
  end
  else
  begin
    inherited SetActive(False);
    StopAll;
  end;
end;

procedure TRALMQTTBroker.StartListeners;
var
  vFolder: string;
  vThreads, vInt: IntegerRAL;

  procedure Open(APort, AKind: IntegerRAL);
  var
    vListener: TRALMQTTListener;
    vFamily: TRALIPFamily;
    vAddress: StringRAL;
  begin
    if APort <= 0 then
      Exit;
    vListener := TRALMQTTListener.Create;
    try
      vListener.Kind := AKind;
      vListener.Socket := TRALSocket.Create;
      if IPConfig.IPv6Enabled then
      begin
        vFamily := mifAny;
        vAddress := IPConfig.IPv6Bind;
        if RALSameName(vAddress, '::') then
          vAddress := '';
      end
      else
      begin
        vFamily := mifIPv4;
        vAddress := IPConfig.IPv4Bind;
        if vAddress = '0.0.0.0' then
          vAddress := '';
      end;
      vListener.Socket.Listen(vAddress, APort, vFamily);
      FListeners.Add(vListener);
    except
      vListener.Free;
      raise;
    end;
  end;

begin
  FStats[0] := 0;
  for vInt := 1 to High(FStats) do
    FStats[vInt] := 0;
  FStarted := RALMQTTNow;
  // the journal first: what was kept comes back before anyone connects
  if FSessionStore = mskFile then
  begin
    vFolder := string(FDataFolder);
    if vFolder = '' then
      vFolder := RALMQTTDataFolder;
    FreeAndNil(FStore);
    FStore := TRALMQTTBrokerJournal.CreateFile(IncludeTrailingPathDelimiter(vFolder) +
      RALMQTTSafeFileName(StringRAL(Name) + '-' + StringRAL(IntToStr(Port))) + '.broker', FSyncWrites);
    LoadStore;
  end;
  if SSL.Enabled and ((FTLSPort > 0) or (FWebSocketPort > 0) and FWebSocketTLS) then
    FTLSContext := NewTLSContext;
  Open(Port, cListenerTCP);
  if SSL.Enabled then
    Open(FTLSPort, cListenerTLS);
  if FWebSocketTLS then
  begin
    if not SSL.Enabled then
      raise ERALMQTTError.CreateReason(MQTTRC_UnspecifiedError, emMQTTWSSNeedsSSL);
    Open(FWebSocketPort, cListenerWSS);
  end
  else
    Open(FWebSocketPort, cListenerWS);
  vThreads := FThreadCount;
  if vThreads <= 0 then
    vThreads := RALCPUCount;
  FLoop := TRALSocketLoop.Create;
  FLoop.OnAccept := {$IFDEF FPC}@{$ENDIF}Accepted;
  FLoop.OnTimer := {$IFDEF FPC}@{$ENDIF}LoopTimer;
  for vInt := 0 to FListeners.Count - 1 do
    FLoop.AddListener(TRALMQTTListener(FListeners[vInt]).Socket,
      TRALMQTTListener(FListeners[vInt]).Kind);
  FLoop.StartThreads(vThreads);
  FRunning := True;
  for vInt := 0 to FExtensions.Count - 1 do
    TRALMQTTBrokerExtension(FExtensions[vInt]).BrokerStarting(Self);
  FLoop.StartAccepting;
  FLoop.StartTimer;
end;

procedure TRALMQTTBroker.LoopTimer(Sender: TObject);
begin
  Housekeeping;
end;

procedure TRALMQTTBroker.StopAll;
var
  vInt: IntegerRAL;
begin
  if FLoop <> nil then
    FLoop.StopAccepting;
  for vInt := 0 to FExtensions.Count - 1 do
    try
      TRALMQTTBrokerExtension(FExtensions[vInt]).BrokerStopped(Self);
    except
      // the others still stop
    end;
  if FLoop <> nil then
  begin
    FLoop.StopTimer;
    FLoop.StopThreads;
    FreeAndNil(FLoop);
  end;
  for vInt := 0 to FListeners.Count - 1 do
    TObject(FListeners[vInt]).Free;
  FListeners.Clear;
  // the connections are gone: nobody waits for a CONNECT
  FLock.Acquire;
  try
    FPending.Clear;
  finally
    FLock.Release;
  end;
  FRunning := False;
  // the journal writes what it holds when it is freed
  FreeAndNil(FStore);
  // the sessions are reloaded from the journal at the next start
  if FSessionStore = mskFile then
  begin
    FLock.Acquire;
    try
      for vInt := 0 to FSessions.Count - 1 do
        FSessions.Objects[vInt].Free;
      FSessions.Clear;
      FUserSessions.Clear;
      for vInt := 0 to FShares.Count - 1 do
        FShares.Objects[vInt].Free;
      FShares.Clear;
      FTree.Clear;
      ReleaseRetained;
    finally
      FLock.Release;
    end;
  end;
  for vInt := 0 to FRetiredContexts.Count - 1 do
    TObject(FRetiredContexts[vInt]).Free;
  FRetiredContexts.Clear;
  FreeAndNil(FTLSContext);
end;

procedure TRALMQTTBroker.Accepted(ASocket: TRALSocket; AListener: IntegerRAL);
var
  vConn: TRALMQTTBrokerConnection;
begin
  { far past the limit, or an address the plugins refuse (lists, brute force,
    flood): not even a CONNACK, and no slot held until a CONNECT }
  if (ConnectionCount >= FMaxConnections + 16) or
     (ValidateAddress(ASocket.PeerAddress, ASocket.PeerPort, 'MQTT') <> MQTTRC_Success) then
  begin
    ASocket.Free;
    Stat(RALMQTTStatRefused);
    Exit;
  end;
  try
    FLock.Acquire;
    try
      vConn := TRALMQTTBrokerConnection.Create(Self, ASocket, AListener);
      // its address has MaxPendingPerAddress waiting already: it goes (the socket with it)
      if not CountPending(vConn) then
        FreeAndNil(vConn);
    finally
      FLock.Release;
    end;
  except
    ASocket.Free;
    Exit;
  end;
  if vConn = nil then
  begin
    Stat(RALMQTTStatRefused);
    Exit;
  end;
  // the thread with the fewest connections takes it
  FLoop.Adopt(vConn);
end;

function TRALMQTTBroker.CountPending(AConnection: TRALMQTTBrokerConnection): boolean;
var
  vKey: StringRAL;
  vIndex: IntegerRAL;
  vCount: NativeInt;
begin
  Result := True;
  if FMaxPendingPerAddress <= 0 then
    Exit;
  // by prefix, as brute force counts: a client does not get past by rotating its IPv6
  vKey := RALClientPrefix(AConnection.FClient.Address, 32, 64);
  vIndex := FPending.IndexOf(string(vKey));
  if vIndex < 0 then
    vCount := 0
  else
    vCount := NativeInt(FPending.Objects[vIndex]);
  if vCount >= FMaxPendingPerAddress then
  begin
    Result := False;
    Exit;
  end;
  if vIndex < 0 then
    FPending.AddObject(string(vKey), TObject(Pointer(vCount + 1)))
  else
    FPending.Objects[vIndex] := TObject(Pointer(vCount + 1));
  AConnection.FPendingKey := vKey;
end;

procedure TRALMQTTBroker.ReleasePending(AConnection: TRALMQTTBrokerConnection);
var
  vIndex: IntegerRAL;
  vCount: NativeInt;
begin
  if AConnection.FPendingKey = '' then
    Exit;
  vIndex := FPending.IndexOf(string(AConnection.FPendingKey));
  AConnection.FPendingKey := '';
  if vIndex < 0 then
    Exit;
  vCount := NativeInt(FPending.Objects[vIndex]) - 1;
  if vCount <= 0 then
    FPending.Delete(vIndex)
  else
    FPending.Objects[vIndex] := TObject(Pointer(vCount));
end;

function TRALMQTTBroker.ConnectionCount: IntegerRAL;
var
  vInt: IntegerRAL;
begin
  Result := 0;
  if FLoop <> nil then
    Result := FLoop.ConnectionCount;
end;

function TRALMQTTBroker.RunsOnEventLoop: boolean;
begin
  Result := True;
end;

function TRALMQTTBroker.SessionCount: IntegerRAL;
begin
  FLock.Acquire;
  try
    Result := FSessions.Count;
  finally
    FLock.Release;
  end;
end;

function TRALMQTTBroker.FindSession(const AClientID: StringRAL): TRALMQTTBrokerSession;
var
  vIndex: IntegerRAL;
begin
  vIndex := FSessions.IndexOf(string(AClientID));
  if vIndex >= 0 then
    Result := TRALMQTTBrokerSession(FSessions.Objects[vIndex])
  else
    Result := nil;
end;

procedure TRALMQTTBroker.ConnectRoute(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  // reached only when every plugin and authenticator let the CONNECT through
  AResponse.Answer(HTTP_OK, 'ok', 'text/plain');
end;

function TRALMQTTBroker.CheckPermission(const AUser, AClientID, ATopic: StringRAL;
  AAccess: TRALMQTTAccess): boolean;
begin
  Result := FPermissions.Allowed(AUser, AClientID, ATopic, AAccess);
end;

function TRALMQTTBroker.UserAllowed(ASession: TRALMQTTBrokerSession; const ATopic: StringRAL;
  AAccess: TRALMQTTAccess): boolean;
begin
  if ASession = nil then
    Result := True // the broker itself
  else
    Result := FPermissions.Allowed(ASession.FUserName, ASession.FClientID, ATopic, AAccess);
end;

function TRALMQTTBroker.UserAllowedLevels(ASession: TRALMQTTBrokerSession;
  const ALevels: TRALMQTTLevels; ACount: IntegerRAL; AAccess: TRALMQTTAccess): boolean;
begin
  if ASession = nil then
    Result := True // the broker itself
  else
    Result := FPermissions.AllowedLevels(ASession.FUserName, ASession.FClientID, ALevels,
      ACount, AAccess);
end;

{ ---- CONNECT ---- }

function TRALMQTTBroker.CheckCredentials(AClient: TRALMQTTBrokerClient;
  APacket: TRALMQTTConnectPacket; AEnhanced, ASourceProven: boolean;
  out ATrusted: boolean): Byte;
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vIndex: IntegerRAL;
  vAuth: StringRAL;
begin
  { the security plugins and the authenticators see the CONNECT as a request
    to the internal route: the address, and the credentials as Authorization }
  vRequest := NewLoginRequest(AClient.Address, AClient.Port, 'MQTT');
  vResponse := CreateResponse;
  try
    vAuth := '';
    if APacket.HasUserName or APacket.HasPassword then
    begin
      if FPasswordIsToken and APacket.HasPassword then
        vAuth := 'Bearer ' + RALMQTTText(APacket.Password)
      else
        vAuth := 'Basic ' + TRALBase64.Encode(APacket.UserName + ':' + RALMQTTText(APacket.Password));
      vRequest.Params.AddParam('Authorization', vAuth, rpkHEADER);
      DecodeAuthValue(vRequest, vAuth);
    end;
    ValidateRequest(vRequest, vResponse);
    ATrusted := vRequest.Trusted;
    { a datagram whose source nothing proved (plain UDP): what the
      authenticators say of it counts for nothing, or a forged source would
      block the address it names (brute force leaves a trusted request alone) }
    if not ASourceProven then
      vRequest.Trusted := True;
    { an enhanced authentication (5.0) authenticates by its own exchange: the
      validators above still run (address lists, flood, concurrency), the
      authenticators do not }
    if (vResponse.StatusCode < HTTP_BadRequest) and not AEnhanced then
      ProcessCommands(vRequest, vResponse);
    case vResponse.StatusCode of
      HTTP_OK..299: Result := MQTTRC_Success;
      HTTP_Unauthorized: Result := MQTTRC_BadUserNameOrPassword;
      429: Result := MQTTRC_ConnectionRateExceeded;
      HTTP_ServiceUnavailable: Result := MQTTRC_ServerBusy;
    else
      Result := MQTTRC_NotAuthorized;
    end;
    if (Result <> MQTTRC_Success) or AEnhanced then
      Exit;
    if HasAuthentication then
    begin
      // the user is the one the authenticator accepted, never the declared name
      if vRequest.HasIdentity then
        AClient.FUser := vRequest.Identity.Name;
      { a user name the client declared is the one it proved: a token of another
        subject, or a Basic name cut at a ':', is refused }
      if APacket.HasUserName and (AClient.FUser <> '') and
         (APacket.UserName <> AClient.FUser) then
        Result := MQTTRC_BadUserNameOrPassword;
      Exit;
    end;
    // with no authenticator: Users, or anonymous by AllowAnonymous
    if not APacket.HasUserName then
    begin
      if not FAllowAnonymous then
        Result := MQTTRC_NotAuthorized;
      Exit;
    end;
    vIndex := FUsers.IndexOfName(string(APacket.UserName));
    if vIndex >= 0 then
    begin
      if RALSameSecret(StringRAL(FUsers.ValueFromIndex[vIndex]), RALMQTTText(APacket.Password)) then
        AClient.FUser := APacket.UserName
      else
        Result := MQTTRC_BadUserNameOrPassword;
    end
    else if FUsers.Count > 0 then
      Result := MQTTRC_BadUserNameOrPassword
    else if not FAllowAnonymous then
      Result := MQTTRC_NotAuthorized;
    { Users judged a name and a password: brute force hears the verdict, as it
      hears an authenticator's, when the source is proven }
    if (FUsers.Count > 0) and ASourceProven then
    begin
      if Result = MQTTRC_Success then
        ReportAttempt(vRequest, vResponse, raaPassed)
      else
        ReportAttempt(vRequest, vResponse, raaFailed);
    end;
  finally
    vRequest.Free;
    vResponse.Free;
  end;
end;

function TRALMQTTBroker.JudgeConnect(AClient: TRALMQTTBrokerClient;
  APacket: TRALMQTTConnectPacket; AEnhanced, ASourceProven: boolean;
  out ATrusted: boolean): Byte;
begin
  Result := CheckCredentials(AClient, APacket, AEnhanced, ASourceProven, ATrusted);
  if (Result <> MQTTRC_Success) or not Assigned(FOnConnect) then
    Exit;
  FOnConnect(Self, AClient, Result);
  { the application judged a client nothing else proved: the name it declared
    is its user, so per-user rules, %u, the ownership of its client identifier
    and MaxSessionsPerUser hold for it (an enhanced authentication proves one
    later, and a handler may set another) }
  if (Result = MQTTRC_Success) and (AClient.FUser = '') and not AEnhanced then
    AClient.FUser := AClient.FUserName;
end;

procedure TRALMQTTBroker.RefuseConnect(AConnection: TRALMQTTBrokerConnection;
  AVersion: TRALMQTTVersion; AReasonCode: Byte; const AReason: StringRAL);
var
  vAck: TRALMQTTConnackPacket;
begin
  Stat(RALMQTTStatRefused);
  AConnection.FVersion := AVersion;
  AConnection.FMaxPacket := 0;
  vAck := TRALMQTTConnackPacket.Create;
  try
    vAck.ReasonCode := AReasonCode;
    if (AVersion = mv50) and (AReason <> '') and AConnection.FProblemInfo then
      vAck.Properties.ReasonString := AReason;
    AConnection.Queue(vAck);
  finally
    vAck.Free;
  end;
  // [MQTT-3.2.2-7]: closed after a refusal; nothing more is read [MQTT-3.1.4-6]
  AConnection.CloseAfterFlush := True;
  AConnection.FPhase := mbpAuth;
  AConnection.FFrames.Reset;
end;

procedure TRALMQTTBroker.HandleConnect(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTConnectPacket);
var
  vCode: Byte;
  vMethod: StringRAL;
  vAlg: TRALMQTTHashAlg;
  vAuth: TRALMQTTServerAuth;
  vData, vResponse: TBytes;
  vResult: TRALMQTTAuthStepResult;
  vReply: TRALMQTTAuthPacket;
begin
  AConnection.FVersion := APacket.Version;
  AConnection.FClient.FVersion := APacket.Version;
  AConnection.FClient.FClientID := APacket.ClientID;
  AConnection.FClient.FUserName := APacket.UserName;
  AConnection.FClient.FCleanStart := APacket.CleanStart;
  AConnection.FClient.FKeepAlive := APacket.KeepAlive;
  AConnection.FClient.FProperties.Assign(APacket.Properties);
  if APacket.Version = mv50 then
  begin
    if APacket.Properties.Has(MQTTP_MaximumPacketSize) then
      AConnection.FMaxPacket := APacket.Properties.MaximumPacketSize;
    if APacket.Properties.Has(MQTTP_ReceiveMaximum) then
      AConnection.FReceiveMax := APacket.Properties.ReceiveMaximum;
    if APacket.Properties.Has(MQTTP_RequestProblemInfo) then
      AConnection.FProblemInfo := APacket.Properties.RequestProblemInfo = 1;
  end;

  if not (APacket.Version in FAllowedVersions) then
  begin
    RefuseConnect(AConnection, APacket.Version, MQTTRC_UnsupportedVersion);
    Exit;
  end;
  // an empty identifier needs a new session (3.1.1: Clean Session) [MQTT-3.1.3-8]
  if (APacket.ClientID = '') and (APacket.Version = mv311) and not APacket.CleanStart then
  begin
    RefuseConnect(AConnection, APacket.Version, MQTTRC_ClientIdNotValid);
    Exit;
  end;
  { the Will Topic is a Topic Name the client publishes to: no wildcard, and not
    the broker's $ topics (a will retained there would be a message every
    subscriber's decoder refuses, or a forged $SYS value) }
  if (APacket.Will <> nil) and ((not RALMQTTValidTopicName(APacket.Will.Topic)) or
     (Pos(StringRAL('$'), APacket.Will.Topic) = 1) or TopicTooDeep(APacket.Will.Topic)) then
  begin
    if APacket.Version = mv50 then
      RefuseConnect(AConnection, mv50, MQTTRC_TopicNameInvalid,
        StringRAL(Format(emMQTTInvalidTopic, [string(APacket.Will.Topic)])))
    else
    begin
      // 3.1.1 has no code for it: the connection closes without a CONNACK
      Stat(RALMQTTStatRefused);
      AConnection.CloseAfterFlush := True;
      AConnection.FPhase := mbpAuth;
      AConnection.FFrames.Reset;
    end;
    Exit;
  end;
  if ConnectionCount > FMaxConnections then
  begin
    RefuseConnect(AConnection, APacket.Version, MQTTRC_ServerBusy);
    Exit;
  end;

  vCode := JudgeConnect(AConnection.FClient, APacket, (APacket.Version = mv50) and
    APacket.Properties.Has(MQTTP_AuthMethod) and
    (FAuthMethods.IndexOf(string(APacket.Properties.AuthMethod)) >= 0), True,
    AConnection.FTrusted);
  if vCode <> MQTTRC_Success then
  begin
    RefuseConnect(AConnection, APacket.Version, vCode);
    Exit;
  end;

  // enhanced authentication (5.0): SCRAM here, others by OnAuthChallenge
  vMethod := APacket.Properties.AuthMethod;
  if (APacket.Version = mv50) and APacket.Properties.Has(MQTTP_AuthMethod) then
  begin
    if FAuthMethods.IndexOf(string(vMethod)) < 0 then
    begin
      RefuseConnect(AConnection, mv50, MQTTRC_BadAuthMethod);
      Exit;
    end;
    AConnection.FAuthMethod := vMethod;
    AConnection.FAuthStep := 0;
    vData := APacket.Properties.AuthData;
    if RALMQTTSCRAMAlg(vMethod, vAlg) then
    begin
      vAuth := TRALMQTTServerAuth.Create;
      vAuth.SCRAM := TRALMQTTSCRAMServer.Create(vAlg, {$IFDEF FPC}@{$ENDIF}FindSCRAMUser_);
      AConnection.FAuthExchange := vAuth;
      try
        vResponse := vAuth.SCRAM.Step(vData);
      except
        on e: Exception do
        begin
          RefuseConnect(AConnection, mv50, MQTTRC_NotAuthorized, StringRAL(e.Message));
          Exit;
        end;
      end;
      vResult := masContinue;
    end
    else
    begin
      vResponse := nil;
      vResult := masFail;
      if Assigned(FOnAuthChallenge) then
        FOnAuthChallenge(Self, AConnection.FClient, vMethod, 0, vData, vResponse, vResult);
    end;
    case vResult of
      masSuccess:
        FinishConnect(AConnection, APacket, vResponse);
      masContinue:
      begin
        // the CONNECT waits for the end of the exchange
        AConnection.FPendingConnect := TRALMQTTConnectPacket.Create;
        AConnection.FPendingConnect.Version := APacket.Version;
        AConnection.FPendingConnect.ClientID := APacket.ClientID;
        AConnection.FPendingConnect.CleanStart := APacket.CleanStart;
        AConnection.FPendingConnect.KeepAlive := APacket.KeepAlive;
        if APacket.HasUserName then
          AConnection.FPendingConnect.UserName := APacket.UserName;
        AConnection.FPendingConnect.Properties.Assign(APacket.Properties);
        if APacket.Will <> nil then
        begin
          AConnection.FPendingConnect.Will := TRALMQTTWill.Create;
          AConnection.FPendingConnect.Will.Assign(APacket.Will);
        end;
        AConnection.FPhase := mbpAuth;
        vReply := TRALMQTTAuthPacket.Create;
        try
          vReply.ReasonCode := MQTTRC_ContinueAuthentication; // [MQTT-4.12.0-2]
          vReply.Properties.AuthMethod := vMethod;
          vReply.Properties.AuthData := vResponse;
          AConnection.Queue(vReply);
        finally
          vReply.Free;
        end;
      end;
    else
      RefuseConnect(AConnection, mv50, MQTTRC_NotAuthorized);
    end;
    Exit;
  end;
  FinishConnect(AConnection, APacket, nil);
end;

procedure TRALMQTTBroker.FinishConnect(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTConnectPacket; const AAuthData: TBytes);
var
  vSession: TRALMQTTBrokerSession;
  vAck: TRALMQTTConnackPacket;
  vPresent: boolean;
  vClientID, vUser: StringRAL;
  vExpiry: Cardinal;
  vKeepAlive: Word;
  vCode: Byte;
begin
  vClientID := APacket.ClientID;
  vUser := AConnection.FClient.FUser;
  vAck := TRALMQTTConnackPacket.Create;
  FLock.Acquire;
  try
    if vClientID = '' then
    begin
      // [MQTT-3.1.3-6], [MQTT-3.2.2-16]: a new identifier nobody uses
      repeat
        Inc(FAssignedCount);
        vClientID := 'ral-' + RALMQTTRandomId(12);
      until FindSession(vClientID) = nil;
      if APacket.Version = mv50 then
        vAck.Properties.AssignedClientId := vClientID;
    end;
    AConnection.FClient.FClientID := vClientID;
    vSession := FindSession(vClientID);
    { a client identifier belongs to the user whose session holds it: nobody
      else resumes it, takes it over or cleans it (rules by ClientID and %c
      protect nothing otherwise) }
    if (vSession <> nil) and not vSession.FClaimable and (vSession.FUserName <> vUser) then
    begin
      RefuseConnect(AConnection, APacket.Version, MQTTRC_ClientIdNotValid,
        StringRAL(emMQTTClientIdOwned));
      Exit;
    end;
    // a session claimed counts for its user as a new one would (MaxSessionsPerUser)
    if (vSession <> nil) and vSession.FClaimable and (vSession.FUserName <> vUser) and
       (not APacket.CleanStart) and UserFull(vUser) then
    begin
      RefuseConnect(AConnection, APacket.Version, MQTTRC_QuotaExceeded,
        StringRAL(emMQTTSessionLimit));
      Exit;
    end;
    // the will is a publication of this user: refused now, not dropped when it is due
    if (APacket.Will <> nil) and
       not FPermissions.Allowed(vUser, vClientID, APacket.Will.Topic, maWrite) then
    begin
      RefuseConnect(AConnection, APacket.Version, MQTTRC_NotAuthorized);
      Exit;
    end;

    // session expiry: 3.1.1 keeps a session forever unless Clean Session
    if APacket.Version = mv50 then
      vExpiry := APacket.Properties.SessionExpiry
    else if APacket.CleanStart then
      vExpiry := 0
    else
      vExpiry := cSessionForever;
    if (FMaxSessionExpiry > 0) and (vExpiry > FMaxSessionExpiry) then
    begin
      vExpiry := FMaxSessionExpiry;
      if APacket.Version = mv50 then
        vAck.Properties.SessionExpiry := vExpiry;
    end;

    // the same identifier connected elsewhere: that one goes [MQTT-3.1.4-3]
    if vSession <> nil then
      vSession := TakeOver(vSession);
    // [MQTT-3.1.2-4]: Clean Start drops what there was
    if (vSession <> nil) and APacket.CleanStart then
    begin
      RemoveSession(vSession);
      vSession := nil;
    end;
    vPresent := vSession <> nil;
    if vSession = nil then
    begin
      // MaxSessions, MaxSessionsPerUser: no room for one more
      vSession := NewSession(vClientID, vUser, vCode);
      if vSession = nil then
      begin
        RefuseConnect(AConnection, APacket.Version, vCode, StringRAL(emMQTTSessionLimit));
        Exit;
      end;
    end;
    SetSessionUser(vSession, vUser);
    if vSession.FClaimable then
    begin
      // claimed: what its former user was sent waits only if this one may read it
      vSession.FClaimable := False;
      DropUnreadable(vSession);
    end;
    vSession.FVersion := APacket.Version;
    vSession.FExpiry := vExpiry;
    vSession.FPersistent := vExpiry > 0;
    vSession.FConnection := AConnection;
    vSession.FWillAt := 0;
    FreeAndNil(vSession.FWill);
    if APacket.Will <> nil then
    begin
      vSession.FWill := TRALMQTTWill.Create;
      vSession.FWill.Assign(APacket.Will);
    end;
    // only a session that outlives its connection is written: a clean one costs no record
    if FStore <> nil then
    begin
      if vSession.FPersistent then
      begin
        FStore.SessionPut(vClientID, vExpiry, APacket.Version, vUser);
        vSession.FJournaled := True;
      end
      else if vSession.FJournaled then
      begin
        FStore.SessionDel(vClientID);
        vSession.FJournaled := False;
      end;
    end;
    AConnection.FSession := vSession;
    AConnection.FPhase := mbpConnected;
    AConnection.FConnectedAt := RALMQTTNow;
    AConnection.FIncomingQuota := 0;
    // accepted: it waits no more, and the packet limit is MaxPacketSize from here
    ReleasePending(AConnection);
    AConnection.FFrames.MaxPacketSize := FMaxPacketSize;
    if AConnection.FWebSocket <> nil then
      AConnection.FWebSocket.MaxFrame := FMaxPacketSize;

    // keep alive: the client's, or the one this broker imposes [MQTT-3.2.2-21]
    vKeepAlive := APacket.KeepAlive;
    if (FServerKeepAlive > 0) and (APacket.Version = mv50) then
    begin
      vKeepAlive := FServerKeepAlive;
      vAck.Properties.ServerKeepAlive := FServerKeepAlive;
    end;
    AConnection.FKeepAliveMS := Int64RAL(vKeepAlive) * 1000;
    AConnection.FAliasIn.Reset(FTopicAliasMaximum);

    vAck.SessionPresent := vPresent; // [MQTT-3.2.2-2]
    vAck.ReasonCode := MQTTRC_Success;
    if APacket.Version = mv50 then
    begin
      if FReceiveMaximum <> 65535 then
        vAck.Properties.ReceiveMaximum := FReceiveMaximum;
      if FMaximumQoS < mqQoS2 then
        vAck.Properties.MaximumQoS := Ord(FMaximumQoS);
      if not FRetainAvailable then
        vAck.Properties.RetainAvailable := 0;
      vAck.Properties.MaximumPacketSize := FMaxPacketSize;
      if FTopicAliasMaximum > 0 then
        vAck.Properties.TopicAliasMaximum := FTopicAliasMaximum;
      if not FWildcardSubscriptions then
        vAck.Properties.WildcardAvailable := 0;
      if not FSubscriptionIdentifiers then
        vAck.Properties.SubIdAvailable := 0;
      if not FSharedSubscriptions then
        vAck.Properties.SharedAvailable := 0;
      if (FResponseInformation <> '') and (APacket.Properties.RequestResponseInfo = 1) then
        vAck.Properties.ResponseInfo := StringRAL(StringReplace(string(FResponseInformation), '%c',
          string(vClientID), [rfReplaceAll]));
      if AConnection.FAuthMethod <> '' then
      begin
        vAck.Properties.AuthMethod := AConnection.FAuthMethod; // [MQTT-4.12.0-5]
        if AAuthData <> nil then
          vAck.Properties.AuthData := AAuthData;
      end;
    end;
    AConnection.Queue(vAck); // [MQTT-3.2.0-1]: before anything else
    Stat(RALMQTTStatConnects);
    // what the session kept goes now, in order [MQTT-4.4.0-1], as the window lets it
    if vPresent then
      ResendInflight(vSession);
    if vSession.FShortLived and (vSession.FWindow > 0) then
      vSession.FWindow := vSession.FWindow div 2
    else
      vSession.FWindow := AConnection.FReceiveMax;
    if vSession.FWindow < 1 then
      vSession.FWindow := 1;
    FillFromQueue(vSession);
  finally
    FLock.Release;
    vAck.Free;
  end;
end;

{ ---- packets ---- }

procedure TRALMQTTBroker.HandlePacket(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTPacket);
var
  vPing: TRALMQTTPingrespPacket;
begin
  case AConnection.FPhase of
    mbpConnect:
    begin
      HandleConnect(AConnection, TRALMQTTConnectPacket(APacket));
      Exit;
    end;
    mbpAuth:
    begin
      // during the exchange only AUTH and DISCONNECT are taken [MQTT-3.1.2-30]
      if APacket is TRALMQTTAuthPacket then
        HandleAuth(AConnection, TRALMQTTAuthPacket(APacket))
      else if not (APacket is TRALMQTTDisconnectPacket) then
        AConnection.CloseAfterFlush := True
      else
        AConnection.CloseAfterFlush := True;
      Exit;
    end;
    mbpConnected:
      { taken over: nothing more it sends is served (the handlers check again
        under the lock, where the takeover sets it) }
      if AConnection.FSession = nil then
        Exit;
  else
    Exit;
  end;
  case APacket.PacketType of
    mptCONNECT:
      // a second CONNECT is a protocol error [MQTT-3.1.0-2]
      RALMQTTMalformed(emMQTTSecondConnect, MQTTRC_ProtocolError);
    mptPUBLISH:
      HandlePublish(AConnection, TRALMQTTPublishPacket(APacket));
    mptPUBACK, mptPUBREC, mptPUBREL, mptPUBCOMP:
      HandleAck(AConnection, TRALMQTTAckPacket(APacket));
    mptSUBSCRIBE:
      HandleSubscribe(AConnection, TRALMQTTSubscribePacket(APacket));
    mptUNSUBSCRIBE:
      HandleUnsubscribe(AConnection, TRALMQTTUnsubscribePacket(APacket));
    mptPINGREQ:
    begin
      vPing := TRALMQTTPingrespPacket.Create;
      try
        AConnection.Queue(vPing); // [MQTT-3.12.4-1]
      finally
        vPing.Free;
      end;
    end;
    mptDISCONNECT:
      HandleDisconnect(AConnection, TRALMQTTDisconnectPacket(APacket));
    mptAUTH:
      HandleAuth(AConnection, TRALMQTTAuthPacket(APacket));
  else
    // CONNACK, SUBACK...: what only a server sends
    RALMQTTMalformed(Format(emMQTTUnexpectedPacket,
      [string(RALMQTTPacketName(APacket.PacketType))]), MQTTRC_ProtocolError);
  end;
end;

procedure TRALMQTTBroker.HandlePublish(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTPublishPacket);
var
  vSession: TRALMQTTBrokerSession;
  vMessage: TRALMQTTBrokerMessage;
  vCode: Byte;
  vDiscard: boolean;
  vAck: TRALMQTTAckPacket;
  vTopic: StringRAL;
  vDuplicate: boolean;
  vTicket: Int64RAL;
begin
  // what this broker said it does not take [MQTT-3.2.2-12], [MQTT-3.2.2-13]
  if Ord(APacket.QoS) > Ord(FMaximumQoS) then
    RALMQTTMalformed(emMQTTQoSTooHigh, MQTTRC_QoSNotSupported);
  if APacket.Retain and not FRetainAvailable then
    RALMQTTMalformed(emMQTTRetainNotSupported, MQTTRC_RetainNotSupported);
  if APacket.Properties.SubscriptionIdCount > 0 then // [MQTT-3.3.4-6]
    RALMQTTMalformed(emMQTTSubIdFromClient, MQTTRC_ProtocolError);
  vTopic := AConnection.FAliasIn.Resolve(APacket.Topic, APacket.Properties.TopicAlias,
    APacket.Properties.Has(MQTTP_TopicAlias));
  // $-topics are the broker's: a client cannot publish there
  if (Pos(StringRAL('$'), vTopic) = 1) or TopicTooDeep(vTopic) then
  begin
    vCode := MQTTRC_TopicNameInvalid;
    vDiscard := True;
  end
  else
  begin
    vCode := MQTTRC_Success;
    vDiscard := False;
  end;
  if (APacket.Properties.PayloadFormat = 1) and not RALMQTTValidBytes(APacket.Payload) then
    vCode := MQTTRC_PayloadFormatInvalid;

  Stat(RALMQTTStatReceived);
  vDuplicate := False;
  vTicket := 0;
  FLock.Acquire;
  try
    { read under the lock: a takeover sets it to nil (and may free the session),
      and a connection taken over is served no more }
    vSession := AConnection.FSession;
    if vSession = nil then
      Exit;
    if APacket.QoS = mqQoS2 then
    begin
      vDuplicate := vSession.FIncoming.IndexOf(Pointer(NativeUInt(APacket.PacketId))) >= 0;
      // more QoS 2 in flight than announced [MQTT-3.3.4-9 on the other side]
      if (not vDuplicate) and (vSession.FIncoming.Count >= FReceiveMaximum) then
        RALMQTTMalformed(emMQTTReceiveMaximum, MQTTRC_ReceiveMaximumExceeded);
    end;
    if (vCode = MQTTRC_Success) and (not vDuplicate) and
       not UserAllowed(vSession, vTopic, maWrite) then
      vCode := MQTTRC_NotAuthorized;
    // MaxRetainedMessages, MaxRetainedSize: a retained message that would not be kept
    if (vCode = MQTTRC_Success) and (not vDuplicate) and APacket.Retain and FRetainAvailable and
       (APacket.Payload <> nil) and not RetainedFits(vTopic, Length(APacket.Payload)) then
      vCode := MQTTRC_QuotaExceeded;
    if (vCode = MQTTRC_Success) and (not vDuplicate) then
    begin
      vMessage := TRALMQTTBrokerMessage.Create;
      try
        vMessage.FTopic := vTopic;
        vMessage.FPayload := APacket.Payload;
        vMessage.FQoS := APacket.QoS;
        vMessage.FRetain := APacket.Retain;
        vMessage.FProperties.Assign(APacket.Properties);
        vMessage.FProperties.Remove(MQTTP_TopicAlias);
        vMessage.FPublisher := vSession;
        if vMessage.FProperties.Has(MQTTP_MessageExpiry) then
          vMessage.FExpiresAt := vMessage.FReceived +
            Int64RAL(vMessage.FProperties.MessageExpiry) * 1000;
        if Assigned(FOnPublish) then
          FOnPublish(Self, AConnection.FClient, vMessage, vCode, vDiscard);
        if (vCode < $80) and not vDiscard then
          Route(vMessage, vSession);
      finally
        vMessage.Release;
      end;
    end;
    if (APacket.QoS = mqQoS2) and (not vDuplicate) and (vCode < $80) then
    begin
      vSession.FIncoming.Add(Pointer(NativeUInt(APacket.PacketId)));
      // part of the session's state [MQTT-4.1.0-2]: after a restart the DUP is not routed again
      if (FStore <> nil) and vSession.FPersistent then
        FStore.InAdd(vSession.FClientID, APacket.PacketId);
    end;
    // what was stored for absent clients is sealed in order, under the lock
    if FStore <> nil then
      vTicket := FStore.Flush;
  finally
    FLock.Release;
  end;
  { and reaches the disk before the answer (D17), outside the lock: the other
    connections go on meanwhile, and one flush serves all that wait (QoS 0 has
    no answer to wait for it) }
  if (vTicket > 0) and (APacket.QoS > mqQoS0) then
    FStore.Sync(vTicket);

  if vCode >= $80 then
  begin
    { 3.1.1 has no refusal for a PUBLISH: the connection ends [MQTT-3.3.5-2 of 3.1.1] }
    if AConnection.FVersion = mv311 then
    begin
      AConnection.CloseAfterFlush := True;
      Exit;
    end;
  end;
  case APacket.QoS of
    mqQoS1: vAck := TRALMQTTPubackPacket.Create;
    mqQoS2: vAck := TRALMQTTPubrecPacket.Create;
  else
    Exit;
  end;
  try
    vAck.PacketId := APacket.PacketId;
    vAck.ReasonCode := vCode;
    AConnection.Queue(vAck);
  finally
    vAck.Free;
  end;
end;

procedure TRALMQTTBroker.HandleAck(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTAckPacket);
var
  vSession: TRALMQTTBrokerSession;
  vInt: IntegerRAL;
  vOut: TRALMQTTOutMessage;
  vReply: TRALMQTTAckPacket;
  vTicket: Int64RAL;
begin
  if APacket.PacketType = mptPUBREL then
  begin
    // the end of a QoS 2 the client sent: forget its identifier, PUBCOMP [MQTT-4.3.3-11]
    vReply := TRALMQTTPubcompPacket.Create;
    try
      vReply.PacketId := APacket.PacketId;
      vTicket := 0;
      FLock.Acquire;
      try
        // under the lock: a takeover sets it to nil (see HandlePublish)
        vSession := AConnection.FSession;
        if vSession = nil then
          Exit;
        vInt := vSession.FIncoming.IndexOf(Pointer(NativeUInt(APacket.PacketId)));
        if vInt >= 0 then
        begin
          vSession.FIncoming.Delete(vInt);
          if (FStore <> nil) and vSession.FPersistent then
          begin
            FStore.InDel(vSession.FClientID, APacket.PacketId);
            vTicket := FStore.Flush;
          end;
        end
        else
          vReply.ReasonCode := MQTTRC_PacketIdNotFound;
      finally
        FLock.Release;
      end;
      // released on disk before PUBCOMP: the client may reuse the identifier then
      if vTicket > 0 then
        FStore.Sync(vTicket);
      AConnection.Queue(vReply);
    finally
      vReply.Free;
    end;
    Exit;
  end;

  FLock.Acquire;
  try
    vSession := AConnection.FSession;
    if vSession = nil then
      Exit;
    vOut := InflightFind(vSession, APacket.PacketId);
    if vOut = nil then
    begin
      if APacket.PacketType = mptPUBREC then
      begin
        vReply := TRALMQTTPubrelPacket.Create;
        try
          vReply.PacketId := APacket.PacketId;
          vReply.ReasonCode := MQTTRC_PacketIdNotFound;
          AConnection.Queue(vReply);
        finally
          vReply.Free;
        end;
      end;
      Exit;
    end;
    if (APacket.PacketType = mptPUBREC) and (APacket.ReasonCode < $80) and
       (vOut.QoS = mqQoS2) and not vOut.Released then
    begin
      // [MQTT-4.3.3-4]: PUBREL, and the message is the client's now
      vOut.Released := True;
      if (FStore <> nil) and vSession.FPersistent then
        FStore.OutReleased(vSession.FClientID, vOut.JournalId);
      vReply := TRALMQTTPubrelPacket.Create;
      try
        vReply.PacketId := vOut.PacketId;
        AConnection.Queue(vReply);
      finally
        vReply.Free;
      end;
      Exit;
    end;
    // PUBACK, PUBCOMP, or a refusal in PUBREC [MQTT-4.4.0-2]
    if vSession.FWindow < AConnection.FReceiveMax then
      Inc(vSession.FWindow);
    InflightRemove(vSession, vOut);
    vSession.FIds.Release(vOut.PacketId);
    if (FStore <> nil) and vSession.FPersistent then
      FStore.OutDone(vSession.FClientID, vOut.JournalId);
    vOut.Free;
    FillFromQueue(vSession);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.HandleSubscribe(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTSubscribePacket);
var
  vSession: TRALMQTTBrokerSession;
  vAck: TRALMQTTSubackPacket;
  vCodes: TBytes;
  vInt, vIndex: IntegerRAL;
  vItem: TRALMQTTSubscription;
  vShare, vFilter: StringRAL;
  vQoS: TRALMQTTQoS;
  vCode: Byte;
  vSub: TRALMQTTBrokerSub;
  vExisted: boolean;
  vSubId: Cardinal;
  vRetFilters: array of StringRAL;
  vRetQoS: array of TRALMQTTQoS;
  vRetCount: IntegerRAL;
begin
  SetLength(vCodes, APacket.Count);
  vSubId := 0;
  if APacket.Properties.SubscriptionIdCount > 0 then
    vSubId := APacket.Properties.SubscriptionIds[0];
  { the retained messages to send are kept as copies: the lock is let go for the
    SUBACK, and a takeover may free the subscriptions meanwhile }
  SetLength(vRetFilters, APacket.Count);
  SetLength(vRetQoS, APacket.Count);
  vRetCount := 0;
  FLock.Acquire;
  try
    // under the lock: a takeover sets it to nil (see HandlePublish)
    vSession := AConnection.FSession;
    if vSession = nil then
      Exit;
    for vInt := 0 to APacket.Count - 1 do
    begin
      vItem := APacket[vInt];
      vQoS := vItem.QoS;
      if Ord(vQoS) > Ord(FMaximumQoS) then
        vQoS := FMaximumQoS; // [MQTT-3.2.2-10]: taken, at the QoS this broker has
      vCode := Ord(vQoS);
      if not RALMQTTValidTopicFilter(vItem.TopicFilter) then
        vCode := MQTTRC_TopicFilterInvalid
      else if RALMQTTSplitShared(vItem.TopicFilter, vShare, vFilter) and not FSharedSubscriptions then
        vCode := MQTTRC_SharedSubsNotSupported
      else if TopicTooDeep(vFilter) then
        vCode := MQTTRC_TopicFilterInvalid
      else if RALMQTTHasWildcard(vFilter) and not FWildcardSubscriptions then
        vCode := MQTTRC_WildcardSubsNotSupported
      else if (vSubId > 0) and not FSubscriptionIdentifiers then
        vCode := MQTTRC_SubIdsNotSupported
      else if (vShare <> '') and vItem.NoLocal then
        // [MQTT-3.8.3-4]: a protocol error, the connection goes
        RALMQTTMalformed(emMQTTNoLocalShared, MQTTRC_ProtocolError)
      else if not UserAllowed(vSession, vFilter, maRead) then
        vCode := MQTTRC_NotAuthorized;
      if (vCode < $80) and Assigned(FOnSubscribe) then
      begin
        FOnSubscribe(Self, AConnection.FClient, vItem.TopicFilter, vQoS, vCode);
        if vCode < $80 then
          vCode := Ord(vQoS);
      end;
      vCodes[vInt] := vCode;
      if vCode >= $80 then
        Continue;

      // the same filter replaces the subscription [MQTT-3.8.4-3]
      vIndex := vSession.FSubscriptions.IndexOf(string(vItem.TopicFilter));
      vExisted := vIndex >= 0;
      if vExisted then
        vSub := TRALMQTTBrokerSub(vSession.FSubscriptions.Objects[vIndex])
      else if (FMaxSubscriptions > 0) and (vSession.FSubscriptions.Count >= FMaxSubscriptions) then
      begin
        // MaxSubscriptions: one more is not kept
        vCodes[vInt] := MQTTRC_QuotaExceeded;
        Continue;
      end
      else
      begin
        vSub := TRALMQTTBrokerSub.Create;
        vSub.Session := vSession;
        vSub.Text := vItem.TopicFilter;
        vSub.Filter := vFilter;
        vSub.ShareName := vShare;
        vSession.FSubscriptions.AddObject(string(vItem.TopicFilter), vSub);
        AttachSub(vSub);
      end;
      vSub.QoS := vQoS;
      vSub.NoLocal := vItem.NoLocal;
      vSub.RetainAsPublished := vItem.RetainAsPublished;
      vSub.RetainHandling := vItem.RetainHandling;
      vSub.SubId := vSubId;
      if (FStore <> nil) and vSession.FPersistent then
        FStore.SubPut(vSession.FClientID, vItem.TopicFilter, Ord(vQoS) or
          (Ord(vItem.NoLocal) shl 2) or (Ord(vItem.RetainAsPublished) shl 3) or
          (Ord(vItem.RetainHandling) shl 4), vSubId);
      // retained messages, by Retain Handling [MQTT-3.3.1-9..11]; never for a share
      if (vShare = '') and ((vItem.RetainHandling = mrhSendOnSubscribe) or
         ((vItem.RetainHandling = mrhSendIfNew) and not vExisted)) then
      begin
        vRetFilters[vRetCount] := vFilter;
        vRetQoS[vRetCount] := vQoS;
        Inc(vRetCount);
      end;
    end;
  finally
    FLock.Release;
  end;

  vAck := TRALMQTTSubackPacket.Create;
  try
    vAck.PacketId := APacket.PacketId; // [MQTT-3.8.4-2]
    vAck.ReasonCodes := vCodes;
    AConnection.Queue(vAck);
  finally
    vAck.Free;
  end;
  if vRetCount = 0 then
    Exit;
  // the retained ones after the SUBACK, if the session is still this connection's
  FLock.Acquire;
  try
    if AConnection.FSession = vSession then
      for vInt := 0 to vRetCount - 1 do
        SendRetained(vSession, vRetFilters[vInt], vRetQoS[vInt], vSubId);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.HandleUnsubscribe(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTUnsubscribePacket);
var
  vSession: TRALMQTTBrokerSession;
  vAck: TRALMQTTUnsubackPacket;
  vCodes: TBytes;
  vInt, vIndex: IntegerRAL;
  vSub: TRALMQTTBrokerSub;
begin
  SetLength(vCodes, APacket.Filters.Count);
  FLock.Acquire;
  try
    // under the lock: a takeover sets it to nil (see HandlePublish)
    vSession := AConnection.FSession;
    if vSession = nil then
      Exit;
    for vInt := 0 to APacket.Filters.Count - 1 do
    begin
      vIndex := vSession.FSubscriptions.IndexOf(APacket.Filters[vInt]);
      if vIndex < 0 then
        vCodes[vInt] := MQTTRC_NoSubscriptionExisted
      else
      begin
        vSub := TRALMQTTBrokerSub(vSession.FSubscriptions.Objects[vIndex]);
        DetachSub(vSub);
        vSession.FSubscriptions.Delete(vIndex);
        if (FStore <> nil) and vSession.FPersistent then
          FStore.SubDel(vSession.FClientID, vSub.Text);
        vSub.Free;
        vCodes[vInt] := MQTTRC_Success;
      end;
    end;
  finally
    FLock.Release;
  end;
  vAck := TRALMQTTUnsubackPacket.Create;
  try
    vAck.PacketId := APacket.PacketId;
    vAck.ReasonCodes := vCodes;
    AConnection.Queue(vAck);
  finally
    vAck.Free;
  end;
end;

procedure TRALMQTTBroker.HandleAuth(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTAuthPacket);
var
  vAuth: TRALMQTTServerAuth;
  vAlg: TRALMQTTHashAlg;
  vResponse: TBytes;
  vResult: TRALMQTTAuthStepResult;
  vReply: TRALMQTTAuthPacket;
  vPending: TRALMQTTConnectPacket;
  vUser: StringRAL;
begin
  // the method must stay the one of the CONNECT [MQTT-4.12.0-5], [MQTT-4.12.1-1]
  if (AConnection.FAuthMethod = '') or
     (APacket.Properties.AuthMethod <> AConnection.FAuthMethod) then
    RALMQTTMalformed(emMQTTUnexpectedAuth, MQTTRC_ProtocolError);
  if APacket.ReasonCode = MQTTRC_ReAuthenticate then
  begin
    // a new exchange while connected
    if AConnection.FPhase <> mbpConnected then
      RALMQTTMalformed(emMQTTUnexpectedAuth, MQTTRC_ProtocolError);
    FreeAndNil(AConnection.FAuthExchange);
    AConnection.FAuthStep := 0;
    if RALMQTTSCRAMAlg(AConnection.FAuthMethod, vAlg) then
    begin
      vAuth := TRALMQTTServerAuth.Create;
      vAuth.SCRAM := TRALMQTTSCRAMServer.Create(vAlg, {$IFDEF FPC}@{$ENDIF}FindSCRAMUser_);
      AConnection.FAuthExchange := vAuth;
    end;
  end
  else if APacket.ReasonCode <> MQTTRC_ContinueAuthentication then
    RALMQTTMalformed(emMQTTUnexpectedAuth, MQTTRC_ProtocolError);

  Inc(AConnection.FAuthStep);
  vResult := masFail;
  vResponse := nil;
  vUser := AConnection.FClient.FUser;
  try
    if AConnection.FAuthExchange <> nil then
    begin
      vAuth := TRALMQTTServerAuth(AConnection.FAuthExchange);
      vResponse := vAuth.SCRAM.Step(APacket.Properties.AuthData);
      if not vAuth.SCRAM.Done then
        vResult := masContinue
      else if vAuth.SCRAM.Accepted then
      begin
        vResult := masSuccess;
        AConnection.FClient.FUser := vAuth.SCRAM.UserName;
      end;
    end
    else if Assigned(FOnAuthChallenge) then
      FOnAuthChallenge(Self, AConnection.FClient, AConnection.FAuthMethod,
        AConnection.FAuthStep, APacket.Properties.AuthData, vResponse, vResult);
  except
    vResult := masFail;
  end;
  // a SCRAM proof was judged: brute force counts it as it counts a password
  if (AConnection.FAuthExchange <> nil) and
     TRALMQTTServerAuth(AConnection.FAuthExchange).SCRAM.Done then
    ReportLogin(AConnection.FClient.Address, AConnection.FClient.Port, AConnection.FTrusted,
      TRALMQTTServerAuth(AConnection.FAuthExchange).SCRAM.Accepted);
  if vResult = masSuccess then
  begin
    { the user proved is the user: the CONNECT's declared name must be the SCRAM
      one (a custom handler decides that itself), and a re-authentication
      cannot change who owns the connection }
    if AConnection.FPhase = mbpAuth then
    begin
      if (AConnection.FAuthExchange <> nil) and AConnection.FPendingConnect.HasUserName and
         (AConnection.FPendingConnect.UserName <> AConnection.FClient.FUser) then
      begin
        RefuseConnect(AConnection, mv50, MQTTRC_BadUserNameOrPassword);
        Exit;
      end;
    end
    else if AConnection.FClient.FUser <> vUser then
    begin
      AConnection.FClient.FUser := vUser;
      vResult := masFail;
    end;
  end;

  case vResult of
    masContinue:
    begin
      vReply := TRALMQTTAuthPacket.Create;
      try
        vReply.ReasonCode := MQTTRC_ContinueAuthentication;
        vReply.Properties.AuthMethod := AConnection.FAuthMethod;
        vReply.Properties.AuthData := vResponse;
        AConnection.Queue(vReply);
      finally
        vReply.Free;
      end;
    end;
    masSuccess:
      if AConnection.FPhase = mbpAuth then
      begin
        vPending := AConnection.FPendingConnect;
        AConnection.FPendingConnect := nil;
        try
          FinishConnect(AConnection, vPending, vResponse);
        finally
          vPending.Free;
        end;
      end
      else
      begin
        // re-authentication accepted: AUTH 0x00
        vReply := TRALMQTTAuthPacket.Create;
        try
          vReply.ReasonCode := MQTTRC_Success;
          vReply.Properties.AuthMethod := AConnection.FAuthMethod;
          vReply.Properties.AuthData := vResponse;
          AConnection.Queue(vReply);
        finally
          vReply.Free;
        end;
      end;
  else
    if AConnection.FPhase = mbpAuth then
      RefuseConnect(AConnection, mv50, MQTTRC_NotAuthorized)
    else
    begin
      // [MQTT-4.12.1-2]: a failed re-authentication ends the connection
      SendDisconnect(AConnection, MQTTRC_NotAuthorized);
      AConnection.CloseAfterFlush := True;
    end;
  end;
end;

procedure TRALMQTTBroker.HandleDisconnect(AConnection: TRALMQTTBrokerConnection;
  APacket: TRALMQTTDisconnectPacket);
var
  vSession: TRALMQTTBrokerSession;
begin
  // a normal DISCONNECT discards the will; 0x04 keeps it [MQTT-3.14.4-3]
  AConnection.FWillDiscard := APacket.ReasonCode <> MQTTRC_DisconnectWithWill;
  AConnection.FDisconnectReason := APacket.ReasonCode;
  if (AConnection.FVersion = mv50) and APacket.Properties.Has(MQTTP_SessionExpiry) then
  begin
    FLock.Acquire;
    try
      // under the lock: a takeover sets it to nil (see HandlePublish)
      vSession := AConnection.FSession;
      if vSession <> nil then
      begin
        // 0 in the CONNECT cannot become non-zero in the DISCONNECT (3.14.2.2.2)
        if (vSession.FExpiry = 0) and (APacket.Properties.SessionExpiry > 0) then
          RALMQTTMalformed(emMQTTSessionExpiryChange, MQTTRC_ProtocolError);
        vSession.FExpiry := APacket.Properties.SessionExpiry;
        // the broker's ceiling holds here as in the CONNECT
        if (FMaxSessionExpiry > 0) and (vSession.FExpiry > FMaxSessionExpiry) then
          vSession.FExpiry := FMaxSessionExpiry;
        vSession.FPersistent := vSession.FExpiry > 0;
        // the new expiry is what a restart must see (0: the session goes at the close)
        if (FStore <> nil) and vSession.FJournaled and vSession.FPersistent then
          FStore.SessionPut(vSession.FClientID, vSession.FExpiry, vSession.FVersion,
          vSession.FUserName);
      end;
    finally
      FLock.Release;
    end;
  end;
  AConnection.CloseAfterFlush := True;
end;

procedure TRALMQTTBroker.SendDisconnect(AConnection: TRALMQTTBrokerConnection;
  AReasonCode: Byte; const AReason: StringRAL);
var
  vPacket: TRALMQTTDisconnectPacket;
begin
  // 3.1.1 has no DISCONNECT from the server: the connection just closes
  if (AConnection.FVersion <> mv50) or (AConnection.FPhase <> mbpConnected) then
    Exit;
  vPacket := TRALMQTTDisconnectPacket.Create;
  try
    vPacket.ReasonCode := AReasonCode;
    if (AReason <> '') and AConnection.FProblemInfo then
      vPacket.Properties.ReasonString := AReason;
    AConnection.Queue(vPacket);
  finally
    vPacket.Free;
  end;
end;

procedure TRALMQTTBroker.ConnectionClosed(AConnection: TRALMQTTBrokerConnection);
var
  vSession: TRALMQTTBrokerSession;
  vClient: TRALMQTTBrokerClient;
  vReason: Byte;
begin
  FLock.Acquire;
  try
    ReleasePending(AConnection);
    vSession := AConnection.FSession;
    AConnection.FSession := nil;
    if (vSession <> nil) and (vSession.FConnection = AConnection) then
    begin
      vSession.FConnection := nil;
      vSession.FDisconnectedAt := RALMQTTNow;
      vSession.FShortLived := vSession.FDisconnectedAt - AConnection.FConnectedAt < 5000;
      if AConnection.FWillDiscard then
        FreeAndNil(vSession.FWill);
      WillLost(vSession);
      // a session without expiry ends with its connection [MQTT-3.1.2-23]
      if vSession.FExpiry = 0 then
        RemoveSession(vSession);
    end;
  finally
    FLock.Release;
  end;
  vReason := AConnection.FDisconnectReason;
  vClient := AConnection.FClient;
  if (vClient <> nil) and (vClient.FClientID <> '') and Assigned(FOnDisconnect) and
     (AConnection.FConnectedAt > 0) then
    try
      FOnDisconnect(Self, vClient, vReason);
    except
      // an event never stops the I/O thread
    end;
  try
    AConnection.FChannel.Close;
  except
    // already broken
  end;
end;

{ ---- routing ---- }

procedure TRALMQTTBroker.AttachSub(ASub: TObject);
var
  vKey: StringRAL;
  vIndex: IntegerRAL;
  vGroup: TRALMQTTShareGroup;
begin
  if TRALMQTTBrokerSub(ASub).ShareName = '' then
  begin
    FTree.Add(TRALMQTTBrokerSub(ASub).Filter, ASub);
    Exit;
  end;
  vKey := TRALMQTTBrokerSub(ASub).ShareName + #0 + TRALMQTTBrokerSub(ASub).Filter;
  vIndex := FShares.IndexOf(string(vKey));
  if vIndex >= 0 then
    vGroup := TRALMQTTShareGroup(FShares.Objects[vIndex])
  else
  begin
    vGroup := TRALMQTTShareGroup.Create;
    vGroup.Key := vKey;
    vGroup.Filter := TRALMQTTBrokerSub(ASub).Filter;
    FShares.AddObject(string(vKey), vGroup);
    FTree.Add(TRALMQTTBrokerSub(ASub).Filter, vGroup);
  end;
  vGroup.Members.Add(ASub);
end;

procedure TRALMQTTBroker.DetachSub(ASub: TObject);
var
  vKey: StringRAL;
  vIndex: IntegerRAL;
  vGroup: TRALMQTTShareGroup;
begin
  if TRALMQTTBrokerSub(ASub).ShareName = '' then
  begin
    FTree.Remove(TRALMQTTBrokerSub(ASub).Filter, ASub);
    Exit;
  end;
  vKey := TRALMQTTBrokerSub(ASub).ShareName + #0 + TRALMQTTBrokerSub(ASub).Filter;
  vIndex := FShares.IndexOf(string(vKey));
  if vIndex < 0 then
    Exit;
  vGroup := TRALMQTTShareGroup(FShares.Objects[vIndex]);
  vGroup.Members.Remove(ASub);
  if vGroup.Members.Count = 0 then
  begin
    FTree.Remove(vGroup.Filter, vGroup);
    FShares.Delete(vIndex);
    vGroup.Free;
  end;
end;

procedure TRALMQTTBroker.DropSubscriptions(ASession: TRALMQTTBrokerSession);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to ASession.FSubscriptions.Count - 1 do
  begin
    DetachSub(TRALMQTTBrokerSub(ASession.FSubscriptions.Objects[vInt]));
    ASession.FSubscriptions.Objects[vInt].Free;
  end;
  ASession.FSubscriptions.Clear;
end;

procedure TRALMQTTBroker.DropUnreadable(ASession: TRALMQTTBrokerSession);
var
  vInt, vKeep: IntegerRAL;
  vOut, vNext: TRALMQTTOutMessage;
begin
  // with no rule everything may be read
  if FPermissions.Count = 0 then
    Exit;
  vOut := TRALMQTTOutMessage(ASession.FInflightFirst);
  while vOut <> nil do
  begin
    vNext := vOut.Next;
    if not UserAllowed(ASession, vOut.Message.FTopic, maRead) then
    begin
      InflightRemove(ASession, vOut);
      ASession.FIds.Release(vOut.PacketId);
      if (FStore <> nil) and ASession.FPersistent then
        FStore.OutDone(ASession.FClientID, vOut.JournalId);
      vOut.Free;
    end;
    vOut := vNext;
  end;
  // the queue is packed in one pass
  vKeep := 0;
  for vInt := 0 to ASession.FQueue.Count - 1 do
  begin
    vOut := TRALMQTTOutMessage(ASession.FQueue[vInt]);
    if UserAllowed(ASession, vOut.Message.FTopic, maRead) then
    begin
      ASession.FQueue[vKeep] := vOut;
      Inc(vKeep);
      Continue;
    end;
    if (FStore <> nil) and ASession.FPersistent then
      FStore.OutDone(ASession.FClientID, vOut.JournalId);
    vOut.Free;
  end;
  ASession.FQueue.Count := vKeep;
end;

function TRALMQTTBroker.TakeOver(ASession: TRALMQTTBrokerSession): TRALMQTTBrokerSession;
var
  vOld: TRALMQTTBrokerConnection;
  vIndex: IntegerRAL;
begin
  Result := ASession;
  vOld := ASession.FConnection;
  if vOld <> nil then
  begin
    SendDisconnect(vOld, MQTTRC_SessionTakenOver);
    vOld.CloseAfterFlush := True;
    // its handlers find no session: what it still sends is not served
    vOld.FSession := nil;
    vOld.FWillDiscard := False;
    { the will of the one taken over goes as for any connection lost: one with
      a delay waits, so the new connection to the session drops it, and a
      Clean Start that ends the session publishes it (RemoveSession) }
    WillLost(ASession);
    ASession.FConnection := nil;
    vOld.Wake;
  end
  else if ASession.FExternal then
  begin
    Result := nil;
    // an extension's client that is away (DetachSession): nobody else holds it
    if not ASession.FAttached then
    begin
      RemoveSession(ASession);
      Exit;
    end;
    { the extension still holds it (MQTT-SN), so it is not freed nor reused
      here: it leaves the tables, counted in MaxSessions until DetachSession
      frees it, and a new one is made }
    DropSubscriptions(ASession);
    vIndex := FSessions.IndexOf(string(ASession.FClientID));
    if (vIndex >= 0) and (FSessions.Objects[vIndex] = ASession) then
    begin
      FSessions.Delete(vIndex);
      UserSessions(ASession.FUserName, -1);
    end;
    ASession.FTakenOver := True;
    Inc(FTakenOverCount);
    // the extension tells its client the session is gone
    if Assigned(ASession.FWake) then
      ASession.FWake(ASession);
  end;
end;

function TRALMQTTBroker.TopicTooDeep(const ATopic: StringRAL): boolean;
begin
  Result := (FMaxTopicLevels > 0) and (RALMQTTTopicLevels(ATopic) > FMaxTopicLevels);
end;

procedure TRALMQTTBroker.UserSessions(const AUser: StringRAL; ADelta: IntegerRAL);
var
  vIndex: IntegerRAL;
  vCount: NativeInt;
begin
  vIndex := FUserSessions.IndexOf(string(AUser));
  if vIndex < 0 then
  begin
    if ADelta > 0 then
      FUserSessions.AddObject(string(AUser), TObject(Pointer(NativeInt(ADelta))));
    Exit;
  end;
  vCount := NativeInt(Pointer(FUserSessions.Objects[vIndex])) + ADelta;
  if vCount <= 0 then
    FUserSessions.Delete(vIndex)
  else
    FUserSessions.Objects[vIndex] := TObject(Pointer(vCount));
end;

procedure TRALMQTTBroker.SetSessionUser(ASession: TRALMQTTBrokerSession; const AUser: StringRAL);
begin
  if ASession.FUserName = AUser then
    Exit;
  UserSessions(ASession.FUserName, -1);
  UserSessions(AUser, 1);
  ASession.FUserName := AUser;
end;

function TRALMQTTBroker.UserFull(const AUser: StringRAL): boolean;
var
  vIndex: IntegerRAL;
begin
  Result := False;
  if FMaxSessionsPerUser <= 0 then
    Exit;
  vIndex := FUserSessions.IndexOf(string(AUser));
  Result := (vIndex >= 0) and
    (NativeInt(Pointer(FUserSessions.Objects[vIndex])) >= FMaxSessionsPerUser);
end;

function TRALMQTTBroker.NewSession(const AClientID, AUser: StringRAL;
  out ACode: Byte): TRALMQTTBrokerSession;
begin
  Result := nil;
  ACode := MQTTRC_QuotaExceeded;
  if ((FMaxSessions > 0) and (FSessions.Count + FTakenOverCount >= FMaxSessions)) or
     UserFull(AUser) then
    Exit;
  ACode := MQTTRC_Success;
  Result := TRALMQTTBrokerSession.Create(Self, AClientID);
  Result.FUserName := AUser;
  FSessions.AddObject(string(AClientID), Result);
  UserSessions(AUser, 1);
end;

function TRALMQTTBroker.RetainedFits(const ATopic: StringRAL; ASize: IntegerRAL): boolean;
var
  vOld: TRALMQTTBrokerMessage;
  vBytes: Int64RAL;
begin
  vOld := TRALMQTTBrokerMessage(FRetained.First(ATopic));
  if (vOld = nil) and (FMaxRetained > 0) and (FRetained.Count >= FMaxRetained) then
  begin
    Result := False;
    Exit;
  end;
  vBytes := FRetainedBytes + Length(ATopic) + ASize;
  if vOld <> nil then
    Dec(vBytes, Length(vOld.FTopic) + Length(vOld.FPayload));
  Result := (FMaxRetainedSize = 0) or (vBytes <= Int64RAL(FMaxRetainedSize));
end;

procedure TRALMQTTBroker.RemoveSession(ASession: TRALMQTTBrokerSession);
var
  vIndex: IntegerRAL;
begin
  // under FLock
  DropSubscriptions(ASession);
  // the session ends: a will that waited for its delay goes now [MQTT-3.1.2-8]
  if ASession.FWill <> nil then
    PublishWill(ASession);
  if ASession.FTakenOver then
    Dec(FTakenOverCount) // out of the tables since the takeover
  else
  begin
    vIndex := FSessions.IndexOf(string(ASession.FClientID));
    if (vIndex >= 0) and (FSessions.Objects[vIndex] = ASession) then
    begin
      FSessions.Delete(vIndex);
      UserSessions(ASession.FUserName, -1);
    end;
  end;
  if (FStore <> nil) and ASession.FJournaled then
    FStore.SessionDel(ASession.FClientID);
  ASession.Free;
end;

procedure TRALMQTTBroker.Route(AMessage: TRALMQTTBrokerMessage; APublisher: TRALMQTTBrokerSession);
type
  TTarget = record
    /// Session to deliver to.
    Session: TRALMQTTBrokerSession;
    /// Highest QoS of its matching subscriptions.
    QoS: TRALMQTTQoS;
    /// Retain flag of the delivery.
    Retain: boolean;
    /// Identifiers of its matching subscriptions.
    SubIds: array of Cardinal;
  end;
var
  vMatches: TList;
  vTargets: array of TTarget;
  vCount, vInt, vT, vTry: IntegerRAL;
  vObj: TObject;
  vSub: TRALMQTTBrokerSub;
  vGroup: TRALMQTTShareGroup;
  vOld: TRALMQTTBrokerMessage;
  vQoS: TRALMQTTQoS;
  vMark: Cardinal;
  vLevels: TRALMQTTLevels;
  vLevelCount: IntegerRAL;

  procedure AddTarget(ASub: TRALMQTTBrokerSub);
  var
    vK: IntegerRAL;
  begin
    // [MQTT-3.8.3-3]: No Local
    if ASub.NoLocal and (ASub.Session = APublisher) then
      Exit;
    if (vLevelCount > 0) and
       not UserAllowedLevels(ASub.Session, vLevels, vLevelCount, maRead) then
      Exit;
    vQoS := ASub.QoS;
    if Ord(AMessage.FQoS) < Ord(vQoS) then
      vQoS := AMessage.FQoS; // [MQTT-3.8.4-8]
    { overlapping subscriptions of one session: one copy, highest QoS, every
      identifier; the session's mark of this pass finds its target at once }
    if ASub.Session.FRouteMark = vMark then
    begin
      vK := ASub.Session.FRouteIndex;
      if Ord(vQoS) > Ord(vTargets[vK].QoS) then
        vTargets[vK].QoS := vQoS;
      vTargets[vK].Retain := vTargets[vK].Retain or (ASub.RetainAsPublished and AMessage.FRetain);
      if ASub.SubId > 0 then
      begin
        SetLength(vTargets[vK].SubIds, Length(vTargets[vK].SubIds) + 1);
        vTargets[vK].SubIds[High(vTargets[vK].SubIds)] := ASub.SubId;
      end;
      Exit;
    end;
    ASub.Session.FRouteMark := vMark;
    ASub.Session.FRouteIndex := vCount;
    if vCount = Length(vTargets) then
      SetLength(vTargets, vCount * 2 + 4);
    vTargets[vCount].Session := ASub.Session;
    vTargets[vCount].QoS := vQoS;
    // [MQTT-3.3.1-12], [MQTT-3.3.1-13]
    vTargets[vCount].Retain := ASub.RetainAsPublished and AMessage.FRetain;
    vTargets[vCount].SubIds := nil;
    if ASub.SubId > 0 then
    begin
      SetLength(vTargets[vCount].SubIds, 1);
      vTargets[vCount].SubIds[0] := ASub.SubId;
    end;
    Inc(vCount);
  end;

begin
  // under FLock
  if Assigned(FOnMessage) then
    try
      FOnMessage(Self, AMessage);
    except
      // looking never breaks the routing
    end;
  // retained: stored, replaced, or removed by an empty one [MQTT-3.3.1-5..7]
  if AMessage.FRetain and FRetainAvailable then
  begin
    vOld := TRALMQTTBrokerMessage(FRetained.First(AMessage.FTopic));
    if AMessage.FPayload = nil then
    begin
      if vOld <> nil then
        DropRetained(vOld);
    end
    else if RetainedFits(AMessage.FTopic, Length(AMessage.FPayload)) then
    begin
      if vOld <> nil then
        DropRetained(vOld);
      AMessage.AddRef;
      FRetained.Add(AMessage.FTopic, AMessage);
      Inc(FRetainedBytes, Length(AMessage.FTopic) + Length(AMessage.FPayload));
      if FStore <> nil then
        FStore.RetainedPut(AMessage.FTopic, EncodeMessage(AMessage));
    end
    else
      // past MaxRetainedMessages or MaxRetainedSize (a will): delivered, not kept
      Stat(RALMQTTStatDropped);
  end;

  // a pass of its own: the sessions it queues for share one record of the journal
  AMessage.FJournalData := 0;
  // the topic is split once for the permissions of every subscriber
  vLevelCount := 0;
  if FPermissions.Count > 0 then
    RALMQTTSplitLevels(AMessage.FTopic, vLevels, vLevelCount);
  vMatches := TList.Create;
  try
    FTree.Match(AMessage.FTopic, vMatches);
    // a new mark: no session targets this message yet (FOnMessage ran before)
    if FRouteMark = High(Cardinal) then
    begin
      // once in 4 billion messages: no old mark may pass for the new ones
      for vInt := 0 to FSessions.Count - 1 do
        TRALMQTTBrokerSession(FSessions.Objects[vInt]).FRouteMark := 0;
      FRouteMark := 0;
    end;
    Inc(FRouteMark);
    vMark := FRouteMark;
    vCount := 0;
    SetLength(vTargets, vMatches.Count);
    for vInt := 0 to vMatches.Count - 1 do
    begin
      vObj := TObject(vMatches[vInt]);
      if vObj is TRALMQTTBrokerSub then
        AddTarget(TRALMQTTBrokerSub(vObj))
      else if vObj is TRALMQTTShareGroup then
      begin
        { a shared group: one member gets it, in turn, a connected one first
          [MQTT-4.8.2-*] }
        vGroup := TRALMQTTShareGroup(vObj);
        vSub := nil;
        for vTry := 0 to vGroup.Members.Count - 1 do
        begin
          vT := (vGroup.Next + vTry) mod vGroup.Members.Count;
          if TRALMQTTBrokerSub(vGroup.Members[vT]).Session.FConnection <> nil then
          begin
            vSub := TRALMQTTBrokerSub(vGroup.Members[vT]);
            vGroup.Next := vT + 1;
            Break;
          end;
        end;
        if (vSub = nil) and (vGroup.Members.Count > 0) then
        begin
          vT := vGroup.Next mod vGroup.Members.Count;
          vSub := TRALMQTTBrokerSub(vGroup.Members[vT]);
          vGroup.Next := vT + 1;
        end;
        if vSub <> nil then
          AddTarget(vSub);
      end;
    end;
    for vInt := 0 to vCount - 1 do
      DeliverTo(vTargets[vInt].Session, AMessage, vTargets[vInt].QoS, vTargets[vInt].Retain,
        vTargets[vInt].SubIds, True);
  finally
    vMatches.Free;
  end;
end;

function TRALMQTTBroker.SendPublish(ASession: TRALMQTTBrokerSession;
  AMessage: TRALMQTTBrokerMessage; AQoS: TRALMQTTQoS; ARetain: boolean;
  const ASubIds: array of Cardinal; APacketId: Word; ADup: boolean): boolean;
var
  vConn: TRALMQTTBrokerConnection;
begin
  Result := False;
  vConn := ASession.FConnection;
  if vConn = nil then
    Exit;
  // too large for the client: dropped as if delivered [MQTT-3.1.2-25]
  Result := vConn.QueuePublish(AMessage, AQoS, ARetain, ASubIds, APacketId, ADup);
  if Result then
    Stat(RALMQTTStatSent)
  else
    Stat(RALMQTTStatDropped);
end;

procedure TRALMQTTBroker.DeliverTo(ASession: TRALMQTTBrokerSession;
  AMessage: TRALMQTTBrokerMessage; AQoS: TRALMQTTQoS; ARetain: boolean;
  const ASubIds: array of Cardinal; AStore: boolean);
var
  vOut: TRALMQTTOutMessage;
  vInt: IntegerRAL;
  vConn: TRALMQTTBrokerConnection;
begin
  // under FLock
  if AMessage.Expired then
  begin
    Stat(RALMQTTStatDropped);
    Exit;
  end;
  if ASession.FExternal then
  begin
    // an extension's client: everything waits, and the extension hears it
    vOut := TRALMQTTOutMessage.Create;
    AMessage.AddRef;
    vOut.Message := AMessage;
    vOut.QoS := AQoS;
    vOut.Retain := ARetain;
    if (FMaxQueuedMessages > 0) and (ASession.FQueue.Count >= FMaxQueuedMessages) then
    begin
      TObject(ASession.FQueue[0]).Free;
      ASession.FQueue.Delete(0);
      Stat(RALMQTTStatDropped);
    end;
    ASession.FQueue.Add(vOut);
    if Assigned(ASession.FWake) then
      ASession.FWake(ASession);
    Exit;
  end;
  vConn := ASession.FConnection;
  if AQoS = mqQoS0 then
  begin
    if vConn <> nil then
      SendPublish(ASession, AMessage, mqQoS0, ARetain, ASubIds, 0, False)
    else if FQueueQoS0 then
    begin
      vOut := TRALMQTTOutMessage.Create;
      AMessage.AddRef;
      vOut.Message := AMessage;
      vOut.QoS := mqQoS0;
      vOut.Retain := ARetain;
      SetLength(vOut.SubIds, Length(ASubIds));
      for vInt := 0 to High(ASubIds) do
        vOut.SubIds[vInt] := ASubIds[vInt];
      ASession.FQueue.Add(vOut);
    end;
    Exit;
  end;
  vOut := TRALMQTTOutMessage.Create;
  AMessage.AddRef;
  vOut.Message := AMessage;
  vOut.QoS := AQoS;
  vOut.Retain := ARetain;
  SetLength(vOut.SubIds, Length(ASubIds));
  for vInt := 0 to High(ASubIds) do
    vOut.SubIds[vInt] := ASubIds[vInt];
  // a client away, or at its Receive Maximum: the message waits [MQTT-3.3.4-9]
  if (FMaxQueuedMessages > 0) and (ASession.FQueue.Count >= FMaxQueuedMessages) then
  begin
    // the oldest goes, the newest stays
    if (FStore <> nil) and ASession.FPersistent then
      FStore.OutDone(ASession.FClientID, TRALMQTTOutMessage(ASession.FQueue[0]).JournalId);
    TObject(ASession.FQueue[0]).Free;
    ASession.FQueue.Delete(0);
    Stat(RALMQTTStatDropped);
  end;
  if AStore and (FStore <> nil) and ASession.FPersistent then
  begin
    // the message is written once per pass, every session refers to it
    if AMessage.FJournalData = 0 then
      AMessage.FJournalData := FStore.DataPut(EncodeMessage(AMessage));
    vOut.JournalId := FStore.OutPut(ASession.FClientID, AMessage.FJournalData, Ord(AQoS),
      ARetain);
  end;
  ASession.FQueue.Add(vOut);
  FillFromQueue(ASession);
end;

procedure TRALMQTTBroker.FillFromQueue(ASession: TRALMQTTBrokerSession);
var
  vOut: TRALMQTTOutMessage;
  vConn: TRALMQTTBrokerConnection;
  vLimit: IntegerRAL;
  vRel: TRALMQTTPubrelPacket;
begin
  // under FLock: what waits goes while the client takes more [MQTT-4.9.0-2]
  vConn := ASession.FConnection;
  if vConn = nil then
    Exit;
  vLimit := vConn.FReceiveMax;
  if (ASession.FWindow > 0) and (ASession.FWindow < vLimit) then
    vLimit := ASession.FWindow;
  // what was in flight before goes first, in order: PUBLISH with DUP, or PUBREL
  vOut := TRALMQTTOutMessage(ASession.FInflightFirst);
  if ASession.FOnWire = ASession.FInflightCount then
    vOut := nil; // nothing waits to go again: the count says so without a walk
  if (ASession.FInflightCount > 0) and (ASession.FOnWire >= vLimit) then
    Exit;
  while vOut <> nil do
  begin
    if ASession.FOnWire >= vLimit then
      Exit;
    if not vOut.Pending then
    begin
      vOut := vOut.Next;
      Continue;
    end;
    { a client that does not read: the rest waits until it read down to a
      quarter (Serve), and half of the outbox stays for the answers }
    if vConn.OutboxFull then
    begin
      vConn.FOutboxBlocked := True;
      Exit;
    end;
    vOut.Pending := False;
    Inc(ASession.FOnWire);
    if vOut.Released then
    begin
      vRel := TRALMQTTPubrelPacket.Create;
      try
        vRel.PacketId := vOut.PacketId;
        vConn.QueuePacket(vRel, True);
      finally
        vRel.Free;
      end;
    end
    else
      SendPublish(ASession, vOut.Message, vOut.QoS, vOut.Retain, vOut.SubIds, vOut.PacketId, True);
  end;
  while ASession.FQueue.Count > 0 do
  begin
    vOut := TRALMQTTOutMessage(ASession.FQueue[0]);
    if vOut.Message.Expired then
    begin
      // [MQTT-3.3.2-5]: expired before it could start
      ASession.FQueue.Delete(0);
      if (FStore <> nil) and ASession.FPersistent then
        FStore.OutDone(ASession.FClientID, vOut.JournalId);
      vOut.Free;
      Stat(RALMQTTStatDropped);
      Continue;
    end;
    if vConn.OutboxFull then
    begin
      vConn.FOutboxBlocked := True;
      Break;
    end;
    if vOut.QoS = mqQoS0 then
    begin
      ASession.FQueue.Delete(0);
      SendPublish(ASession, vOut.Message, mqQoS0, vOut.Retain, vOut.SubIds, 0, False);
      vOut.Free;
      Continue;
    end;
    if ASession.FOnWire >= vLimit then
      Break;
    vOut.PacketId := ASession.FIds.Next;
    if vOut.PacketId = 0 then
      Break;
    ASession.FQueue.Delete(0);
    vOut.Pending := False;
    InflightAdd(ASession, vOut);
    if (FStore <> nil) and ASession.FPersistent then
      FStore.OutSent(ASession.FClientID, vOut.JournalId, vOut.PacketId);
    if not SendPublish(ASession, vOut.Message, vOut.QoS, vOut.Retain, vOut.SubIds,
         vOut.PacketId, False) then
    begin
      // too large for this client: done with, as if delivered
      InflightRemove(ASession, vOut);
      ASession.FIds.Release(vOut.PacketId);
      if (FStore <> nil) and ASession.FPersistent then
        FStore.OutDone(ASession.FClientID, vOut.JournalId);
      vOut.Free;
    end;
  end;
end;

procedure TRALMQTTBroker.Refill(AConnection: TRALMQTTBrokerConnection);
begin
  FLock.Acquire;
  try
    // under the lock: a takeover sets it to nil
    if (AConnection.FSession <> nil) and (AConnection.FSession.FConnection = AConnection) then
      FillFromQueue(AConnection.FSession);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.ResendInflight(ASession: TRALMQTTBrokerSession);
var
  vOut: TRALMQTTOutMessage;
begin
  // under FLock: all of it goes again, in order (FillFromQueue sends it)
  vOut := TRALMQTTOutMessage(ASession.FInflightFirst);
  while vOut <> nil do
  begin
    vOut.Pending := True;
    vOut := vOut.Next;
  end;
  ASession.FOnWire := 0;
end;

procedure TRALMQTTBroker.SendRetained(ASession: TRALMQTTBrokerSession; const AFilter: StringRAL;
  AQoS: TRALMQTTQoS; ASubId: Cardinal);
var
  vInt: IntegerRAL;
  vMessage: TRALMQTTBrokerMessage;
  vQoS: TRALMQTTQoS;
  vIds: array of Cardinal;
  vList: TList;
begin
  // under FLock
  SetLength(vIds, 0);
  if ASubId > 0 then
  begin
    SetLength(vIds, 1);
    vIds[0] := ASubId;
  end;
  // only the branches of the retained tree the filter can match
  vList := TList.Create;
  try
    FRetained.MatchNames(AFilter, vList);
    for vInt := 0 to vList.Count - 1 do
    begin
      vMessage := TRALMQTTBrokerMessage(vList[vInt]);
      if vMessage.Expired then
      begin
        DropRetained(vMessage);
        Continue;
      end;
      if not UserAllowed(ASession, vMessage.FTopic, maRead) then
        Continue;
      vQoS := AQoS;
      if Ord(vMessage.FQoS) < Ord(vQoS) then
        vQoS := vMessage.FQoS;
      { a record of its own in the journal: the one of an earlier pass may be
        gone in a compaction }
      vMessage.FJournalData := 0;
      // a retained message sent for a subscription carries RETAIN 1
      DeliverTo(ASession, vMessage, vQoS, True, vIds, True);
    end;
  finally
    vList.Free;
  end;
end;

procedure TRALMQTTBroker.DropRetained(AMessage: TRALMQTTBrokerMessage);
begin
  // under FLock
  FRetained.Remove(AMessage.FTopic, AMessage);
  Dec(FRetainedBytes, Length(AMessage.FTopic) + Length(AMessage.FPayload));
  if FStore <> nil then
    FStore.RetainedDel(AMessage.FTopic);
  AMessage.Release;
end;

procedure TRALMQTTBroker.ReleaseRetained;
var
  vList: TList;
  vInt: IntegerRAL;
begin
  vList := TList.Create;
  try
    FRetained.All(vList);
    for vInt := 0 to vList.Count - 1 do
      TRALMQTTBrokerMessage(vList[vInt]).Release;
    FRetained.Clear;
    FRetainedBytes := 0;
  finally
    vList.Free;
  end;
end;

procedure TRALMQTTBroker.WillLost(ASession: TRALMQTTBrokerSession);
begin
  // under FLock
  if ASession.FWill = nil then
    Exit;
  if (ASession.FVersion = mv50) and (ASession.FWill.Properties.WillDelay > 0) and
     (ASession.FExpiry > 0) then
    ASession.FWillAt := RALMQTTNow + Int64RAL(ASession.FWill.Properties.WillDelay) * 1000
  else
    PublishWill(ASession);
end;

procedure TRALMQTTBroker.PublishWill(ASession: TRALMQTTBrokerSession);
var
  vMessage: TRALMQTTBrokerMessage;
  vWill: TRALMQTTWill;
begin
  // under FLock
  vWill := ASession.FWill;
  ASession.FWill := nil;
  ASession.FWillAt := 0;
  if vWill = nil then
    Exit;
  try
    if not UserAllowed(ASession, vWill.Topic, maWrite) then
      Exit;
    vMessage := TRALMQTTBrokerMessage.Create;
    try
      vMessage.FTopic := vWill.Topic;
      vMessage.FPayload := vWill.Payload;
      vMessage.FQoS := vWill.QoS;
      if Ord(vMessage.FQoS) > Ord(FMaximumQoS) then
        vMessage.FQoS := FMaximumQoS;
      // [MQTT-3.1.2-14], [MQTT-3.1.2-15]
      vMessage.FRetain := vWill.Retain and FRetainAvailable;
      vMessage.FProperties.Assign(vWill.Properties);
      vMessage.FProperties.Remove(MQTTP_WillDelay);
      if vMessage.FProperties.Has(MQTTP_MessageExpiry) then
        vMessage.FExpiresAt := vMessage.FReceived +
          Int64RAL(vMessage.FProperties.MessageExpiry) * 1000;
      Route(vMessage, ASession);
    finally
      vMessage.Release;
    end;
  finally
    vWill.Free;
  end;
end;

procedure TRALMQTTBroker.Housekeeping;
var
  vInt: IntegerRAL;
  vSession: TRALMQTTBrokerSession;
  vNow: Int64RAL;
  vExpiry: Cardinal;
begin
  vNow := RALMQTTNow;
  FLock.Acquire;
  try
    for vInt := FSessions.Count - 1 downto 0 do
    begin
      vSession := TRALMQTTBrokerSession(FSessions.Objects[vInt]);
      if vSession.FConnection <> nil then
        Continue;
      // a delayed will whose time came
      if (vSession.FWillAt > 0) and (vNow >= vSession.FWillAt) then
        PublishWill(vSession);
      { MaxSessionExpiry holds for what the journal kept too: a session of an
        older version or of a higher limit, the 3.1.1 ones "forever" }
      vExpiry := vSession.FExpiry;
      if (FMaxSessionExpiry > 0) and (vExpiry > FMaxSessionExpiry) then
        vExpiry := FMaxSessionExpiry;
      // the session expired [MQTT-4.1.0-2]; its will goes with it (RemoveSession)
      if (vExpiry <> cSessionForever) and (vSession.FDisconnectedAt > 0) and
         (vNow - vSession.FDisconnectedAt >= Int64RAL(vExpiry) * 1000) then
        RemoveSession(vSession);
    end;
    if FStore <> nil then
      FStore.Flush;
  finally
    FLock.Release;
  end;
  { what no acknowledgement waited for (QoS 0, a delivery acknowledged, an
    expiry) reaches the file within a pass, and a compaction is swapped in }
  if FStore <> nil then
    FStore.SyncAll;
  if FSysTopics and (FSysInterval > 0) and
     ((vNow - FStarted) div 1000 mod FSysInterval = 0) then
    PublishSys;
end;

procedure TRALMQTTBroker.PublishSys;

  procedure Sys(const ATopic, AValue: StringRAL);
  var
    vMessage: TRALMQTTBrokerMessage;
  begin
    vMessage := TRALMQTTBrokerMessage.Create;
    try
      vMessage.FTopic := '$SYS/broker/' + ATopic;
      vMessage.FPayload := RALMQTTBytes(AValue);
      vMessage.FRetain := True;
      Route(vMessage, nil);
    finally
      vMessage.Release;
    end;
  end;

begin
  FLock.Acquire;
  try
    Sys('version', 'PascalRAL ' + StringRAL(RALVERSION));
    Sys('uptime', StringRAL(IntToStr((RALMQTTNow - FStarted) div 1000)) + ' seconds');
    Sys('clients/connected', StringRAL(IntToStr(ConnectionCount)));
    Sys('clients/total', StringRAL(IntToStr(FSessions.Count)));
    Sys('messages/received', StringRAL(IntToStr(FStats[RALMQTTStatReceived])));
    Sys('messages/sent', StringRAL(IntToStr(FStats[RALMQTTStatSent])));
    Sys('messages/dropped', StringRAL(IntToStr(FStats[RALMQTTStatDropped])));
    Sys('bytes/received', StringRAL(IntToStr(FStats[RALMQTTStatBytesIn])));
    Sys('bytes/sent', StringRAL(IntToStr(FStats[RALMQTTStatBytesOut])));
    Sys('retained messages/count', StringRAL(IntToStr(FRetained.Count)));
  finally
    FLock.Release;
  end;
end;

{ ---- the application's side ---- }

procedure TRALMQTTBroker.Publish(const ATopic: StringRAL; const APayload: TBytes;
  AQoS: TRALMQTTQoS; ARetain: boolean; AProperties: TRALMQTTProperties);
var
  vMessage: TRALMQTTBrokerMessage;
  vTicket: Int64RAL;
begin
  if (not RALMQTTValidTopicName(ATopic)) or TopicTooDeep(ATopic) then
    raise ERALMQTTError.CreateReason(MQTTRC_TopicNameInvalid,
      Format(emMQTTInvalidTopic, [string(ATopic)]));
  vMessage := TRALMQTTBrokerMessage.Create;
  try
    vMessage.FTopic := ATopic;
    vMessage.FPayload := APayload;
    vMessage.FQoS := AQoS;
    vMessage.FRetain := ARetain;
    if AProperties <> nil then
      vMessage.FProperties.Assign(AProperties);
    if vMessage.FProperties.Has(MQTTP_MessageExpiry) then
      vMessage.FExpiresAt := vMessage.FReceived +
        Int64RAL(vMessage.FProperties.MessageExpiry) * 1000;
    vTicket := 0;
    FLock.Acquire;
    try
      if ARetain and FRetainAvailable and (APayload <> nil) and
         not RetainedFits(ATopic, Length(APayload)) then
        raise ERALMQTTError.CreateReason(MQTTRC_QuotaExceeded, emMQTTRetainedLimit);
      Route(vMessage, nil);
      if FStore <> nil then
        vTicket := FStore.Flush;
    finally
      FLock.Release;
    end;
    // on the disk when Publish returns, as for a client's acknowledgement
    if vTicket > 0 then
      FStore.Sync(vTicket);
  finally
    vMessage.Release;
  end;
end;

procedure TRALMQTTBroker.Publish(const ATopic, APayload: StringRAL; AQoS: TRALMQTTQoS;
  ARetain: boolean);
begin
  Publish(ATopic, RALMQTTBytes(APayload), AQoS, ARetain, nil);
end;

procedure TRALMQTTBroker.Clients(AList: TStrings; AConnected: boolean);
var
  vInt: IntegerRAL;
begin
  AList.Clear;
  FLock.Acquire;
  try
    for vInt := 0 to FSessions.Count - 1 do
      if (not AConnected) or
         (TRALMQTTBrokerSession(FSessions.Objects[vInt]).FConnection <> nil) then
        AList.Add(FSessions[vInt]);
  finally
    FLock.Release;
  end;
end;

function TRALMQTTBroker.DisconnectClient(const AClientID: StringRAL; AReasonCode: Byte): boolean;
var
  vSession: TRALMQTTBrokerSession;
  vConn: TRALMQTTBrokerConnection;
begin
  Result := False;
  FLock.Acquire;
  try
    vSession := FindSession(AClientID);
    if (vSession = nil) or (vSession.FConnection = nil) then
      Exit;
    vConn := vSession.FConnection;
    SendDisconnect(vConn, AReasonCode);
    vConn.FDisconnectReason := AReasonCode;
    vConn.CloseAfterFlush := True;
    vConn.Wake;
    Result := True;
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.ClearRetained(const ATopic: StringRAL);
var
  vList: TList;
  vInt: IntegerRAL;
  vMessage: TRALMQTTBrokerMessage;
begin
  FLock.Acquire;
  try
    if ATopic <> '' then
    begin
      vMessage := TRALMQTTBrokerMessage(FRetained.First(ATopic));
      if vMessage <> nil then
        DropRetained(vMessage);
      Exit;
    end;
    vList := TList.Create;
    try
      FRetained.All(vList);
      for vInt := 0 to vList.Count - 1 do
        DropRetained(TRALMQTTBrokerMessage(vList[vInt]));
    finally
      vList.Free;
    end;
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.Retained(const AFilter: StringRAL; AList: TStrings);
var
  vList: TList;
  vInt: IntegerRAL;
  vMessage: TRALMQTTBrokerMessage;
begin
  AList.Clear;
  vList := TList.Create;
  FLock.Acquire;
  try
    FRetained.MatchNames(AFilter, vList);
    for vInt := 0 to vList.Count - 1 do
    begin
      vMessage := TRALMQTTBrokerMessage(vList[vInt]);
      if not vMessage.Expired then
        AList.Add(string(vMessage.FTopic + '=' + vMessage.AsString));
    end;
  finally
    FLock.Release;
    vList.Free;
  end;
end;

function TRALMQTTBroker.RetainedMessage(const ATopic: StringRAL): TRALMQTTBrokerMessage;
var
  vSource: TRALMQTTBrokerMessage;
begin
  Result := nil;
  FLock.Acquire;
  try
    vSource := TRALMQTTBrokerMessage(FRetained.First(ATopic));
    if (vSource = nil) or vSource.Expired then
      Exit;
    Result := TRALMQTTBrokerMessage.Create;
    Result.FTopic := vSource.FTopic;
    Result.FPayload := Copy(vSource.FPayload, 0, Length(vSource.FPayload));
    Result.FQoS := vSource.FQoS;
    Result.FRetain := True;
    Result.FProperties.Assign(vSource.FProperties);
  finally
    FLock.Release;
  end;
end;

{ ---- extensions (the MQTT-SN gateway) ---- }

procedure TRALMQTTBroker.AddExtension(AExtension: TRALMQTTBrokerExtension);
begin
  if FExtensions.IndexOf(AExtension) < 0 then
    FExtensions.Add(AExtension);
  if FRunning then
    AExtension.BrokerStarting(Self);
end;

procedure TRALMQTTBroker.RemoveExtension(AExtension: TRALMQTTBrokerExtension);
begin
  if FExtensions <> nil then
    FExtensions.Remove(AExtension);
end;

function TRALMQTTBroker.AttachSession(const AClientID: StringRAL; ACleanStart: boolean;
  AExpiry: Cardinal; out ASessionPresent: boolean; const AUser: StringRAL): TRALMQTTBrokerSession;
var
  vCode: Byte;
begin
  Result := AttachSession(AClientID, ACleanStart, AExpiry, ASessionPresent, AUser, vCode);
end;

function TRALMQTTBroker.AttachSession(const AClientID: StringRAL; ACleanStart: boolean;
  AExpiry: Cardinal; out ASessionPresent: boolean; const AUser: StringRAL;
  out AReasonCode: Byte): TRALMQTTBrokerSession;
begin
  ASessionPresent := False;
  AReasonCode := MQTTRC_Success;
  FLock.Acquire;
  try
    Result := FindSession(AClientID);
    // the identifier belongs to the user whose session holds it (see FinishConnect)
    if (Result <> nil) and not Result.FClaimable and (Result.FUserName <> AUser) then
    begin
      Result := nil;
      AReasonCode := MQTTRC_ClientIdNotValid;
      Exit;
    end;
    // a session claimed counts for its user as a new one would (MaxSessionsPerUser)
    if (Result <> nil) and Result.FClaimable and (Result.FUserName <> AUser) and
       (not ACleanStart) and UserFull(AUser) then
    begin
      Result := nil;
      AReasonCode := MQTTRC_QuotaExceeded;
      Exit;
    end;
    { a connection on it goes, and so does the hold of another extension's
      client (a second gateway); a session nobody holds is resumed as it is }
    if (Result <> nil) and ((Result.FConnection <> nil) or Result.FAttached) then
      Result := TakeOver(Result);
    if (Result <> nil) and ACleanStart then
    begin
      RemoveSession(Result);
      Result := nil;
    end;
    ASessionPresent := Result <> nil;
    if Result = nil then
    begin
      // MaxSessions, MaxSessionsPerUser: no room for one more
      Result := NewSession(AClientID, AUser, AReasonCode);
      if Result = nil then
        Exit;
    end;
    SetSessionUser(Result, AUser);
    if Result.FClaimable then
    begin
      Result.FClaimable := False;
      DropUnreadable(Result);
    end;
    // the broker's ceiling holds for an extension's client too
    if (FMaxSessionExpiry > 0) and (AExpiry > FMaxSessionExpiry) then
      AExpiry := FMaxSessionExpiry;
    Result.FExpiry := AExpiry;
    Result.FAttached := True;
    Result.FPersistent := False; // an SN client's session lives in memory
    if (FStore <> nil) and Result.FJournaled then
      FStore.SessionDel(AClientID);
    Result.FJournaled := False;
    Result.FDisconnectedAt := 0;
    // a new connection to the session: a will waiting for its delay is dropped [MQTT-3.1.3-9]
    FreeAndNil(Result.FWill);
    Result.FWillAt := 0;
    // what a connection had in flight is the extension's to deliver, from the queue
    InflightToQueue(Result);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.DetachSession(ASession: TRALMQTTBrokerSession; AClean: boolean);
begin
  FLock.Acquire;
  try
    // a session taken over is out of the tables: nothing would ever free it
    if AClean or ASession.FTakenOver then
      RemoveSession(ASession)
    else
    begin
      ASession.FDisconnectedAt := RALMQTTNow;
      { nobody holds it nor is woken until the client attaches again: what comes
        waits in the queue, an extension that stopped may be freed, and a
        connection that takes the identifier over frees it }
      ASession.FAttached := False;
      ASession.FWake := nil;
    end;
  finally
    FLock.Release;
  end;
end;

function TRALMQTTBroker.SubscribeSession(ASession: TRALMQTTBrokerSession;
  const AFilter: StringRAL; AQoS: TRALMQTTQoS): Byte;
var
  vSub: TRALMQTTBrokerSub;
  vShare, vFilter: StringRAL;
  vIndex: IntegerRAL;
begin
  RALMQTTSplitShared(AFilter, vShare, vFilter);
  if (not RALMQTTValidTopicFilter(AFilter)) or TopicTooDeep(vFilter) then
  begin
    Result := MQTTRC_TopicFilterInvalid;
    Exit;
  end;
  FLock.Acquire;
  try
    // a session taken over subscribes nothing: it is no longer the client's
    if ASession.FTakenOver or not UserAllowed(ASession, vFilter, maRead) then
    begin
      Result := MQTTRC_NotAuthorized;
      Exit;
    end;
    if Ord(AQoS) > Ord(FMaximumQoS) then
      AQoS := FMaximumQoS;
    vIndex := ASession.FSubscriptions.IndexOf(string(AFilter));
    if vIndex >= 0 then
      vSub := TRALMQTTBrokerSub(ASession.FSubscriptions.Objects[vIndex])
    else if (FMaxSubscriptions > 0) and (ASession.FSubscriptions.Count >= FMaxSubscriptions) then
    begin
      Result := MQTTRC_QuotaExceeded;
      Exit;
    end
    else
    begin
      vSub := TRALMQTTBrokerSub.Create;
      vSub.Session := ASession;
      vSub.Text := AFilter;
      vSub.Filter := vFilter;
      vSub.ShareName := vShare;
      ASession.FSubscriptions.AddObject(string(AFilter), vSub);
      AttachSub(vSub);
    end;
    vSub.QoS := AQoS;
    Result := Ord(AQoS);
    if vShare = '' then
      SendRetained(ASession, vFilter, AQoS, 0);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.UnsubscribeSession(ASession: TRALMQTTBrokerSession;
  const AFilter: StringRAL);
var
  vIndex: IntegerRAL;
  vSub: TRALMQTTBrokerSub;
begin
  FLock.Acquire;
  try
    vIndex := ASession.FSubscriptions.IndexOf(string(AFilter));
    if vIndex < 0 then
      Exit;
    vSub := TRALMQTTBrokerSub(ASession.FSubscriptions.Objects[vIndex]);
    DetachSub(vSub);
    ASession.FSubscriptions.Delete(vIndex);
    vSub.Free;
  finally
    FLock.Release;
  end;
end;

function TRALMQTTBroker.PublishFrom(ASession: TRALMQTTBrokerSession; const ATopic: StringRAL;
  const APayload: TBytes; AQoS: TRALMQTTQoS; ARetain: boolean): Byte;
var
  vMessage: TRALMQTTBrokerMessage;
  vTicket: Int64RAL;
begin
  Result := MQTTRC_Success;
  if not RALMQTTValidTopicName(ATopic) or (Pos(StringRAL('$'), ATopic) = 1) or
     TopicTooDeep(ATopic) then
  begin
    Result := MQTTRC_TopicNameInvalid;
    Exit;
  end;
  vTicket := 0;
  FLock.Acquire;
  try
    // a session taken over publishes nothing: it is no longer the client's
    if ((ASession <> nil) and ASession.FTakenOver) or not UserAllowed(ASession, ATopic, maWrite) then
    begin
      Result := MQTTRC_NotAuthorized;
      Exit;
    end;
    if ARetain and FRetainAvailable and (APayload <> nil) and
       not RetainedFits(ATopic, Length(APayload)) then
    begin
      Result := MQTTRC_QuotaExceeded;
      Exit;
    end;
    vMessage := TRALMQTTBrokerMessage.Create;
    try
      vMessage.FTopic := ATopic;
      vMessage.FPayload := APayload;
      vMessage.FQoS := AQoS;
      if Ord(vMessage.FQoS) > Ord(FMaximumQoS) then
        vMessage.FQoS := FMaximumQoS;
      vMessage.FRetain := ARetain and FRetainAvailable;
      vMessage.FPublisher := ASession;
      Stat(RALMQTTStatReceived);
      Route(vMessage, ASession);
    finally
      vMessage.Release;
    end;
    if FStore <> nil then
      vTicket := FStore.Flush;
  finally
    FLock.Release;
  end;
  // on the disk before the extension acknowledges it, outside the lock
  if (vTicket > 0) and (AQoS > mqQoS0) then
    FStore.Sync(vTicket);
end;

function TRALMQTTBroker.AllowedWithoutSession(const AUser, ATopic: StringRAL;
  AAccess: TRALMQTTAccess): boolean;
begin
  // nothing proves who sent it: judged as AUser, an anonymous one as a CONNECT would be
  Result := ((AUser <> '') or (FAllowAnonymous and not HasAuthentication)) and
    FPermissions.Allowed(AUser, '', ATopic, AAccess);
end;

function TRALMQTTBroker.PublishAs(const AUser, ATopic: StringRAL; const APayload: TBytes;
  AQoS: TRALMQTTQoS; ARetain: boolean): Byte;
begin
  if not AllowedWithoutSession(AUser, ATopic, maWrite) then
    Result := MQTTRC_NotAuthorized
  else
    Result := PublishFrom(nil, ATopic, APayload, AQoS, ARetain);
end;

procedure TRALMQTTBroker.TakeQueued(ASession: TRALMQTTBrokerSession; AList: TList;
  AMax: IntegerRAL);
var
  vInt, vCount: IntegerRAL;
  vOut: TRALMQTTOutMessage;
  vDelivery: TRALMQTTBrokerDelivery;
begin
  FLock.Acquire;
  try
    vCount := ASession.FQueue.Count;
    if (AMax > 0) and (AMax < vCount) then
      vCount := AMax;
    for vInt := 0 to vCount - 1 do
    begin
      vOut := TRALMQTTOutMessage(ASession.FQueue[vInt]);
      vDelivery := TRALMQTTBrokerDelivery.Create;
      vDelivery.FMessage := vOut.Message;
      vDelivery.FQoS := vOut.QoS;
      vDelivery.FRetain := vOut.Retain;
      vOut.Message := nil; // the delivery holds it now
      AList.Add(vDelivery);
      vOut.Free;
    end;
    // the head moves past them: what stays does not move
    ASession.FQueue.DeleteFirst(vCount);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.ReturnQueued(ASession: TRALMQTTBrokerSession; AList: TList);
var
  vInt: IntegerRAL;
  vOut: TRALMQTTOutMessage;
  vDelivery: TRALMQTTBrokerDelivery;
begin
  FLock.Acquire;
  try
    // the queue makes room at its front once, and the deliveries go there in order
    ASession.FQueue.InsertFirst(AList.Count);
    for vInt := 0 to AList.Count - 1 do
    begin
      vDelivery := TRALMQTTBrokerDelivery(AList[vInt]);
      vOut := TRALMQTTOutMessage.Create;
      vOut.Message := vDelivery.FMessage;
      vOut.QoS := vDelivery.FQoS;
      vOut.Retain := vDelivery.FRetain;
      vDelivery.FMessage := nil; // the queue holds it now
      vDelivery.Free;
      ASession.FQueue[vInt] := vOut;
    end;
    AList.Clear;
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTBroker.InflightToQueue(ASession: TRALMQTTBrokerSession);
var
  vOut, vNext: TRALMQTTOutMessage;
  vCount: IntegerRAL;
begin
  if ASession.FInflightCount = 0 then
    Exit;
  // room at the front for all of them, filled in order; the released ones leave it empty
  ASession.FQueue.InsertFirst(ASession.FInflightCount);
  vCount := 0;
  vOut := TRALMQTTOutMessage(ASession.FInflightFirst);
  while vOut <> nil do
  begin
    vNext := vOut.Next;
    InflightRemove(ASession, vOut);
    ASession.FIds.Release(vOut.PacketId);
    if vOut.Released then
      vOut.Free
    else
    begin
      vOut.PacketId := 0;
      vOut.Pending := False;
      ASession.FQueue[vCount] := vOut;
      Inc(vCount);
    end;
    vOut := vNext;
  end;
  // the slots the released ones left go
  while (ASession.FQueue.Count > vCount) and (ASession.FQueue[vCount] = nil) do
    ASession.FQueue.Delete(vCount);
  ASession.FOnWire := 0;
end;

procedure TRALMQTTBroker.SetExternal(ASession: TRALMQTTBrokerSession; AWake: TNotifyEvent);
begin
  FLock.Acquire;
  try
    ASession.FExternal := True;
    ASession.FWake := AWake;
    ASession.FPersistent := False;
    if (FStore <> nil) and ASession.FJournaled then
      FStore.SessionDel(ASession.FClientID);
    ASession.FJournaled := False;
  finally
    FLock.Release;
  end;
end;

function TRALMQTTBroker.ValidateAddress(const AAddress: StringRAL; APort: IntegerRAL;
  const AAgent: StringRAL): Byte;
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
begin
  vRequest := NewLoginRequest(AAddress, APort, AAgent);
  vResponse := CreateResponse;
  try
    ValidateRequest(vRequest, vResponse);
    case vResponse.StatusCode of
      HTTP_OK..299: Result := MQTTRC_Success;
      429: Result := MQTTRC_ConnectionRateExceeded;
      HTTP_ServiceUnavailable: Result := MQTTRC_ServerBusy;
    else
      Result := MQTTRC_NotAuthorized;
    end;
  finally
    vRequest.Free;
    vResponse.Free;
  end;
end;

function TRALMQTTBroker.ValidateListedAddress(const AAddress: StringRAL;
  APort: IntegerRAL): Byte;
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vInt: IntegerRAL;
  vPlugin: TRALServerPlugin;
begin
  vRequest := NewLoginRequest(AAddress, APort, 'MQTT-SN');
  vResponse := CreateResponse;
  try
    // in running order: the white list marks the request trusted before the black list asks
    for vInt := 0 to PluginCount - 1 do
    begin
      vPlugin := GetPlugin(vInt);
      if (vPlugin is TRALIPListPlugin) and vPlugin.AppliesTo(vRequest) then
      begin
        vPlugin.ValidateRequest(vRequest, vResponse);
        if vResponse.StatusCode >= HTTP_BadRequest then
          Break;
      end;
    end;
    if vResponse.StatusCode >= HTTP_BadRequest then
      Result := MQTTRC_NotAuthorized
    else
      Result := MQTTRC_Success;
  finally
    vRequest.Free;
    vResponse.Free;
  end;
end;

function TRALMQTTBroker.NewLoginRequest(const AAddress: StringRAL; APort: IntegerRAL;
  const AAgent: StringRAL): TRALRequest;
begin
  Result := CreateRequest;
  Result.Method := amPOST;
  Result.Query := '/' + cConnectRoute;
  Result.ClientInfo.IP := AAddress;
  Result.ClientInfo.Port := APort;
  Result.ClientInfo.UserAgent := AAgent;
end;

procedure TRALMQTTBroker.ReportLogin(const AAddress: StringRAL; APort: IntegerRAL;
  ATrusted, AAccepted: boolean);
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
begin
  vRequest := NewLoginRequest(AAddress, APort, 'MQTT');
  vResponse := CreateResponse;
  try
    // as the white list judged the CONNECT: a trusted address is not counted
    vRequest.Trusted := ATrusted;
    if AAccepted then
      ReportAttempt(vRequest, vResponse, raaPassed)
    else
      ReportAttempt(vRequest, vResponse, raaFailed);
  finally
    vRequest.Free;
    vResponse.Free;
  end;
end;

function TRALMQTTBroker.LoginClient(const AAddress: StringRAL; APort: IntegerRAL;
  const AListener: StringRAL; APacket: TRALMQTTConnectPacket; AEnhanced: boolean;
  out AUser: StringRAL; out ATrusted: boolean; ASourceProven: boolean): Byte;
var
  vClient: TRALMQTTBrokerClient;
begin
  vClient := TRALMQTTBrokerClient.Create;
  try
    vClient.FAddress := AAddress;
    vClient.FPort := APort;
    vClient.FListener := AListener;
    vClient.FVersion := APacket.Version;
    vClient.FClientID := APacket.ClientID;
    vClient.FUserName := APacket.UserName;
    vClient.FCleanStart := APacket.CleanStart;
    vClient.FKeepAlive := APacket.KeepAlive;
    // the same judgement as HandleConnect's
    Result := JudgeConnect(vClient, APacket, AEnhanced, ASourceProven, ATrusted);
    if Result <> MQTTRC_Success then
      Stat(RALMQTTStatRefused);
    AUser := vClient.FUser;
  finally
    vClient.Free;
  end;
end;

function TRALMQTTBroker.NewSCRAMServer(const AMethod: StringRAL): TRALMQTTSCRAMServer;
var
  vAlg: TRALMQTTHashAlg;
begin
  Result := nil;
  if (FAuthMethods.IndexOf(string(AMethod)) >= 0) and RALMQTTSCRAMAlg(AMethod, vAlg) then
    Result := TRALMQTTSCRAMServer.Create(vAlg, {$IFDEF FPC}@{$ENDIF}FindSCRAMUser_);
end;

function TRALMQTTBroker.TestPorts(out AReport: StringRAL): boolean;
var
  vLines: TStringList;

  procedure Try_(APort: IntegerRAL; const AKind: string);
  var
    vSocket: TRALSocket;
    vFamily: TRALIPFamily;
    vAddress: StringRAL;
  begin
    if APort <= 0 then
      Exit;
    if IPConfig.IPv6Enabled then
    begin
      vFamily := mifAny;
      vAddress := IPConfig.IPv6Bind;
      if RALSameName(vAddress, '::') then
        vAddress := '';
    end
    else
    begin
      vFamily := mifIPv4;
      vAddress := IPConfig.IPv4Bind;
      if vAddress = '0.0.0.0' then
        vAddress := '';
    end;
    vSocket := TRALSocket.Create;
    try
      try
        vSocket.Listen(vAddress, APort, vFamily, 1);
        vLines.Add(Format(cmMQTTPortFree, [APort, AKind]));
      except
        on e: Exception do
        begin
          vLines.Add(Format(cmMQTTPortBusy, [APort, AKind, e.Message]));
          Result := False;
        end;
      end;
    finally
      vSocket.Free;
    end;
  end;

var
  vContext: TRALTLSContext;
begin
  Result := True;
  vLines := TStringList.Create;
  try
    if Active then
      vLines.Add(cmMQTTBrokerRunning)
    else
    begin
      Try_(Port, 'MQTT');
      if SSL.Enabled then
        Try_(FTLSPort, 'MQTT/TLS');
      if FWebSocketTLS then
        Try_(FWebSocketPort, 'WSS')
      else
        Try_(FWebSocketPort, 'WS');
      if SSL.Enabled and ((FTLSPort > 0) or (FWebSocketPort > 0) and FWebSocketTLS) then
        try
          vContext := NewTLSContext;
          vContext.Free;
          vLines.Add(cmMQTTCertificateOk);
        except
          on e: Exception do
          begin
            vLines.Add(Format(cmMQTTCertificateFailed, [e.Message]));
            Result := False;
          end;
        end;
    end;
    AReport := StringRAL(TrimRight(vLines.Text));
  finally
    vLines.Free;
  end;
end;

function TRALMQTTBroker.NewServerContext(ADatagram: boolean): TRALTLSContext;
begin
  if not ADatagram then
  begin
    Result := NewTLSContext;
    Exit;
  end;
  Result := TRALTLSContext.Create(mtrServer, True);
  try
    if SSL.CertPEM <> '' then
      Result.UseCertificatePEM(SSL.CertPEM, SSL.KeyPEM)
    else
      Result.UseCertificateFiles(SSL.CertFile, SSL.KeyFile, SSL.KeyPassword);
    if SSL.RequireClientCert then
      Result.RequestClientCertificate(True, SSL.CAFile);
  except
    Result.Free;
    raise;
  end;
end;

{ TRALMQTTBrokerDelivery }

destructor TRALMQTTBrokerDelivery.Destroy;
begin
  if FMessage <> nil then
    FMessage.Release;
  inherited Destroy;
end;

{ ---- the journal ---- }

function TRALMQTTBroker.EncodeMessage(AMessage: TRALMQTTBrokerMessage): TBytes;
var
  vPacket: TRALMQTTPublishPacket;
begin
  vPacket := TRALMQTTPublishPacket.Create;
  try
    vPacket.Topic := AMessage.FTopic;
    vPacket.Payload := AMessage.FPayload;
    vPacket.QoS := AMessage.FQoS;
    if vPacket.QoS > mqQoS0 then
      vPacket.PacketId := 1;
    vPacket.Retain := AMessage.FRetain;
    vPacket.Properties.Assign(AMessage.FProperties);
    vPacket.Properties.ClearSubscriptionIds;
    Result := vPacket.Encode(mv50);
  finally
    vPacket.Free;
  end;
end;

function TRALMQTTBroker.DecodeMessage(const AData: TBytes): TRALMQTTBrokerMessage;
var
  vPacket: TRALMQTTPublishPacket;
begin
  vPacket := TRALMQTTPublishPacket(TRALMQTTPacket.Decode(@AData[0], Length(AData), mv50));
  try
    Result := TRALMQTTBrokerMessage.Create;
    Result.FTopic := vPacket.Topic;
    Result.FPayload := vPacket.Payload;
    Result.FQoS := vPacket.QoS;
    Result.FRetain := vPacket.Retain;
    Result.FProperties.Assign(vPacket.Properties);
    { the expiry restarts from the load: the time the broker was down does not
      count against it }
    if Result.FProperties.Has(MQTTP_MessageExpiry) then
      Result.FExpiresAt := Result.FReceived + Int64RAL(Result.FProperties.MessageExpiry) * 1000;
  finally
    vPacket.Free;
  end;
end;

procedure TRALMQTTBroker.FindSCRAMUser(const AUserName: StringRAL;
  out ACredential: TRALMQTTSCRAMCredential; out AFound: boolean);
var
  vIndex: IntegerRAL;
begin
  ACredential.Salt := nil;
  ACredential.Iterations := 4096;
  ACredential.StoredKey := nil;
  ACredential.ServerKey := nil;
  ACredential.Password := '';
  AFound := False;
  if Assigned(FOnSCRAMCredential) then
    FOnSCRAMCredential(Self, AUserName, ACredential, AFound);
  if AFound then
    Exit;
  vIndex := FUsers.IndexOfName(string(AUserName));
  if vIndex >= 0 then
  begin
    ACredential.Password := StringRAL(FUsers.ValueFromIndex[vIndex]);
    // a fixed salt per user: the same keys at every exchange
    ACredential.Salt := RALMQTTHash(mhaSHA256, RALMQTTBytes('RAL-SCRAM:' + AUserName));
    SetLength(ACredential.Salt, 16);
    AFound := True;
  end;
end;

function TRALMQTTBroker.FindSCRAMUser_(const AUserName: StringRAL;
  out ACredential: TRALMQTTSCRAMCredential): boolean;
begin
  FindSCRAMUser(AUserName, ACredential, Result);
end;

procedure TRALMQTTBroker.LoadStore;
var
  vState: TRALMQTTJournalState;
  vInt, vMsg, vIndex: IntegerRAL;
  vInfo: TRALMQTTJournalSession;
  vSession: TRALMQTTBrokerSession;
  vSub: TRALMQTTBrokerSub;
  vShare, vFilter: StringRAL;
  vOut: TRALMQTTOutMessage;
  vMessage: TRALMQTTBrokerMessage;
  vMessages: array of TRALMQTTBrokerMessage;
begin
  vState := FStore.TakeState;
  if vState = nil then
    Exit;
  SetLength(vMessages, 0);
  FLock.Acquire;
  try
    for vInt := 0 to vState.Retained.Count - 1 do
    begin
      try
        vMessage := DecodeMessage(TRALMQTTJournalBytes(vState.Retained.Objects[vInt]).Data);
      except
        Continue;
      end;
      FRetained.Add(vMessage.FTopic, vMessage);
      Inc(FRetainedBytes, Length(vMessage.FTopic) + Length(vMessage.FPayload));
    end;
    // a message waiting for many sessions is read once, and they share it
    SetLength(vMessages, vState.Datas.Count);
    for vInt := 0 to vState.Datas.Count - 1 do
      try
        vMessages[vInt] := DecodeMessage(TRALMQTTJournalData(vState.Datas[vInt]).Data);
      except
        vMessages[vInt] := nil;
      end;
    for vInt := 0 to vState.Sessions.Count - 1 do
    begin
      vInfo := TRALMQTTJournalSession(vState.Sessions.Objects[vInt]);
      vSession := TRALMQTTBrokerSession.Create(Self, vInfo.ClientID);
      vSession.FExpiry := vInfo.Expiry;
      vSession.FPersistent := True;
      vSession.FJournaled := True;
      vSession.FVersion := TRALMQTTVersion(vInfo.Version);
      { the session stays its user's; a journal written before the user was kept
        leaves it to the first user that resumes it }
      vSession.FUserName := vInfo.User;
      vSession.FClaimable := not vInfo.HasUser;
      vSession.FDisconnectedAt := RALMQTTNow; // the clock of expiry starts again here
      // QoS 2 received and not released: a PUBLISH sent again is not routed twice
      for vMsg := 0 to vInfo.Incoming.Count - 1 do
        vSession.FIncoming.Add(vInfo.Incoming[vMsg]);
      FSessions.AddObject(string(vInfo.ClientID), vSession);
      UserSessions(vSession.FUserName, 1);
      for vMsg := 0 to vInfo.Subs.Count - 1 do
      begin
        vSub := TRALMQTTBrokerSub.Create;
        vSub.Session := vSession;
        vSub.Text := StringRAL(vInfo.Subs[vMsg]);
        RALMQTTSplitShared(vSub.Text, vShare, vFilter);
        vSub.Filter := vFilter;
        vSub.ShareName := vShare;
        vSub.QoS := TRALMQTTQoS(TRALMQTTJournalSub(vInfo.Subs.Objects[vMsg]).Options and 3);
        vSub.NoLocal := (TRALMQTTJournalSub(vInfo.Subs.Objects[vMsg]).Options and 4) <> 0;
        vSub.RetainAsPublished := (TRALMQTTJournalSub(vInfo.Subs.Objects[vMsg]).Options and 8) <> 0;
        vSub.RetainHandling := TRALMQTTRetainHandling((TRALMQTTJournalSub(vInfo.Subs.Objects[vMsg]).Options shr 4) and 3);
        vSub.SubId := TRALMQTTJournalSub(vInfo.Subs.Objects[vMsg]).SubId;
        vSession.FSubscriptions.AddObject(string(vSub.Text), vSub);
        AttachSub(vSub);
      end;
      for vMsg := 0 to vInfo.Messages.Count - 1 do
      begin
        vIndex := vState.FindData(TRALMQTTJournalMessage(vInfo.Messages[vMsg]).DataId);
        if (vIndex < 0) or (vMessages[vIndex] = nil) then
          Continue;
        vMessage := vMessages[vIndex];
        vMessage.AddRef;
        vOut := TRALMQTTOutMessage.Create;
        vOut.Message := vMessage;
        vOut.QoS := TRALMQTTQoS(TRALMQTTJournalMessage(vInfo.Messages[vMsg]).QoS);
        vOut.Retain := TRALMQTTJournalMessage(vInfo.Messages[vMsg]).Retain;
        vOut.JournalId := TRALMQTTJournalMessage(vInfo.Messages[vMsg]).Id;
        vOut.PacketId := TRALMQTTJournalMessage(vInfo.Messages[vMsg]).PacketId;
        vOut.Released := TRALMQTTJournalMessage(vInfo.Messages[vMsg]).Released;
        if vOut.PacketId <> 0 then
        begin
          // it was in flight: it stays so, and goes again with DUP at the reconnection
          vSession.FIds.Reserve(vOut.PacketId);
          vOut.Pending := True;
          InflightAdd(vSession, vOut);
        end
        else
          vSession.FQueue.Add(vOut);
      end;
    end;
  finally
    FLock.Release;
    // the load's own hold on each message goes; the deliveries keep theirs
    for vInt := 0 to High(vMessages) do
      if vMessages[vInt] <> nil then
        vMessages[vInt].Release;
    vState.Free;
  end;
end;

end.
