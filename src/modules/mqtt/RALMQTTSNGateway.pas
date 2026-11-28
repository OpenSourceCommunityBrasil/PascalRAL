{ The MQTT-SN gateway of the broker, aggregating: each MQTT-SN client is a
  session of the broker itself, with no process apart. UDP, with DTLS when
  asked; versions 1.2 and 2.0 (draft) side by side, each client in its own.
  Sleeping clients get what waited for them when they wake. }
unit RALMQTTSNGateway;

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
  RALTypes,
  RALMQTTTypes, RALMQTTTopic, RALSocket, RALTLS, RALMQTTAuth, RALMQTTSession,
  RALMQTTBroker, RALMQTTSNTypes, RALMQTTSNPacket12, RALMQTTSNPacket20;

type
  /// Versions of MQTT-SN accepted.
  TRALMQTTSNVersions = set of TRALMQTTSNVersion;

  TRALMQTTSNGatewayThread = class;

  { The MQTT-SN gateway, linked to a TRALMQTTBroker by Broker: it starts and
    stops with it. Port is plain UDP, DTLSPort UDP with DTLS (the broker's
    certificate). A CONNECT is judged as the broker judges its own (plugins,
    authenticators, Users, AllowAnonymous, OnConnect, Listener 'udp' or 'dtls'):
    1.2 has no credentials, so its clients are anonymous; 2.0 authenticates by
    PLAIN (a user name and password) or by a SCRAM method of AuthMethods. The
    session belongs to the user proved. A plain datagram proves no source, so a
    PLAIN password refused on Port is not counted by brute force (a forged
    source would block the address it names): serve password logins on
    DTLSPort (Port 0 to turn plain UDP off) or by SCRAM, which brute force
    counts }
  TRALMQTTSNGateway = class(TRALMQTTBrokerExtension)
  private
    FAdvertiseInterval: IntegerRAL;
    FAllowQoSMinusOne: boolean;
    FBroker: TRALMQTTBroker;
    FDTLSPort: IntegerRAL;
    FGatewayId: Byte;
    FMaxClients: IntegerRAL;
    FMaxTopics: IntegerRAL;
    FPort: IntegerRAL;
    FPredefinedTopics: TStrings;
    FQoSMinusOneUser: StringRAL;
    FRetryCount: IntegerRAL;
    FRetryInterval: IntegerRAL;
    /// Thread that serves the clients.
    FThread: TRALMQTTSNGatewayThread;
    FVersions: TRALMQTTSNVersions;

    procedure SetBroker(AValue: TRALMQTTBroker);
    procedure SetPredefinedTopics(AValue: TStrings);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure BrokerStarting(ABroker: TRALMQTTBroker); override;
    procedure BrokerStopped(ABroker: TRALMQTTBroker); override;
    /// MQTT-SN clients known now (connected, asleep or lost but kept).
    function ClientCount: IntegerRAL;
  published
    /// Seconds between ADVERTISE broadcasts; 0 sends none.
    property AdvertiseInterval: IntegerRAL read FAdvertiseInterval write FAdvertiseInterval default 0;
    { QoS -1 publications (no connection) are taken: judged by the server's
      address lists only (anyone can forge their source), as QoSMinusOneUser }
    property AllowQoSMinusOne: boolean read FAllowQoSMinusOne write FAllowQoSMinusOne default True;
    /// The broker it belongs to.
    property Broker: TRALMQTTBroker read FBroker write SetBroker;
    /// UDP port with DTLS; 0 turns it off.
    property DTLSPort: IntegerRAL read FDTLSPort write FDTLSPort default 0;
    /// Gateway id in GWINFO and ADVERTISE.
    property GatewayId: Byte read FGatewayId write FGatewayId default 1;
    { MQTT-SN clients connected at most; records of addresses still connecting, or
      lost and about to go, are kept up to as many again, and past that a new
      address is ignored until some go }
    property MaxClients: IntegerRAL read FMaxClients write FMaxClients default 1000;
    { Topic ids one client gets at most in a session (1000 by default; 0: the 65534
      an id can be). Past it a REGISTER is refused with congestion, a 1.2 SUBSCRIBE
      to a name too, a 2.0 client is sent names, and a message a 1.2 client could
      only get by a new id is dropped. Ids are never reused within a session }
    property MaxTopics: IntegerRAL read FMaxTopics write FMaxTopics
      default RALMQTTSNDefaultMaxTopics;
    { Plain UDP port; 0 turns it off. Nothing proves a source there: brute force
      does not count its PLAIN passwords (use DTLSPort or SCRAM for those) }
    property Port: IntegerRAL read FPort write FPort default RALMQTTSNPort;
    /// Topics known beforehand, id=name (the same in the clients).
    property PredefinedTopics: TStrings read FPredefinedTopics write SetPredefinedTopics;
    { User QoS -1 publications are judged as: they come with no connection, from a
      UDP source anyone can forge, so nothing proves who sent them. The address
      lists judge the source, then Permissions judge this user. Empty: an
      anonymous client, taken only when the broker takes anonymous clients
      (AllowAnonymous and no authenticator): since 2.0 a gateway that took
      QoS -1 from anyone needs one of them. Never $ topics }
    property QoSMinusOneUser: StringRAL read FQoSMinusOneUser write FQoSMinusOneUser;
    /// Times a packet to a client is resent before it is taken as lost.
    property RetryCount: IntegerRAL read FRetryCount write FRetryCount default 5;
    /// Milliseconds between resends.
    property RetryInterval: IntegerRAL read FRetryInterval write FRetryInterval default 10000;
    /// Versions accepted.
    property Versions: TRALMQTTSNVersions read FVersions write FVersions default [sv12, sv20];
  end;

  /// The gateway's thread: both sockets, every client, the timers.
  TRALMQTTSNGatewayThread = class(TThread)
  private
    /// Broker whose sessions the clients use.
    FBroker: TRALMQTTBroker;
    /// Clients by client identifier.
    FByClient: TStringList;
    /// Codec of each version.
    FCodecs: array[TRALMQTTSNVersion] of TRALMQTTSNCodec;
    /// DTLS context of the secure port.
    FDTLSContext: TRALTLSContext;
    /// The gateway component.
    FGateway: TRALMQTTSNGateway;
    /// Guards the clients.
    FLock: TCriticalSection;
    /// Tick of the next ADVERTISE.
    FNextAdvertise: Int64RAL;
    /// Clients by address.
    FPeers: TStringList;
    /// UDP socket of Port.
    FPlain: TRALSocket;
    /// UDP socket of the DTLS port.
    FSecure: TRALSocket;
    /// Wake datagrams sent and not yet read.
    FWakePending: IntegerRAL;
    /// Socket the thread wakes itself through.
    FWaker: TRALSocket;
    /// Address of FWaker.
    FWakerAddress: TRALSocketAddress;

    /// Takes the acknowledgement APacket of a delivery to APeer.
    procedure Acked(APeer: TObject; APacket: TRALMQTTSNPacket);
    /// Publishes a QoS -1 PUBLISH from AFrom, a client without a connection.
    procedure Anonymous(const AFrom: TRALSocketAddress; APacket: TRALMQTTSNPacket);
    /// Answers a CONNECT: will, authentication or CONNACK.
    procedure Connect_(APeer: TObject; APacket: TRALMQTTSNPacket);
    /// Opens the broker session of APeer and sends CONNACK.
    procedure FinishConnect(APeer: TObject);
    /// Acts on a packet from APeer.
    procedure Handle(APeer: TObject; APacket: TRALMQTTSNPacket);
    { Whether a new address may get a record: fewer than twice MaxClients are kept
      (connected, connecting, or lost and about to go) }
    function HasRoom: boolean;
    { The broker judges the CONNECT APacket of APeer (AEnhanced: SCRAM proves the
      user later) and fills its User; 0 accepts, else a 5.0 reason code }
    function Login(APeer: TObject; APacket: TRALMQTTSNPacket; AEnhanced: boolean): Byte;
    /// Ends APeer; APublishWill publishes its will.
    procedure Lost(APeer: TObject; APublishWill: boolean);
    /// Client of AAddress on ASocket; ACreate makes it when missing.
    function PeerOf(ASocket: TRALSocket; const AAddress: TRALSocketAddress; ASecure: boolean;
      ACreate: boolean): TObject;
    /// Decodes a datagram from AFrom and handles it.
    procedure Process(ASocket: TRALSocket; const AFrom: TRALSocketAddress; ASecure: boolean;
      APeer: TObject; const AData: TBytes);
    /// Publishes a PUBLISH of APeer to the broker.
    procedure Publish_(APeer: TObject; APacket: TRALMQTTSNPacket);
    /// Sends APeer its next delivery when none is waiting for an answer.
    procedure Pump(APeer: TObject);
    /// Reads the datagrams waiting on ASocket.
    procedure Receive(ASocket: TRALSocket; ASecure: boolean);
    { Refuses the CONNECT of APeer with ACode (2.0; 1.2 gets congestion or not
      supported) and ends it }
    procedure Refuse(APeer: TObject; ACode: Byte);
    /// Sends APeer a short answer of AKind.
    procedure Reply(APeer: TObject; AKind: TRALMQTTSNKind; AMsgId: Word; ACode: Byte;
      ATopicId: Word = 0);
    /// Gives the deliveries not acknowledged back to the session.
    procedure ReturnPending(APeer: TObject);
    /// Encodes and sends APacket to APeer.
    procedure Send(APeer: TObject; APacket: TRALMQTTSNPacket);
    /// Sends bytes to AAddress, through DTLS on the secure socket.
    procedure SendTo(ASocket: TRALSocket; const AAddress: TRALSocketAddress;
      APacket: TRALMQTTSNPacket; AVersion: TRALMQTTSNVersion);
    /// Subscribes APeer in the broker and answers SUBACK.
    procedure Subscribe_(APeer: TObject; APacket: TRALMQTTSNPacket);
    /// Tells APeer its session was taken over (DISCONNECT) and ends it.
    procedure TakenOver(APeer: TObject);
    /// Resends, keep alive, sleep and ADVERTISE.
    procedure Timers;
    /// Topic name of AId of AType for APeer; empty when unknown.
    function TopicOf(APeer: TObject; AType: TRALMQTTSNTopicType; AId: Word;
      const AName: StringRAL): StringRAL;
    /// Callback of the broker: a session of a client has something to deliver.
    procedure WakeSession(Sender: TObject);
  protected
    procedure Execute; override;
  public
    /// The thread of AGateway, started.
    constructor Create(AGateway: TRALMQTTSNGateway);
    destructor Destroy; override;

    /// Clients known.
    function Count: IntegerRAL;
    /// Wakes the poll.
    procedure Wake;
  end;

implementation

uses
  RALTools, RALMQTTPacket;

const
  /// Listener the broker's OnConnect sees for a client of the plain port.
  cListenerUDP = 'udp';
  /// Listener of a client of the DTLS port.
  cListenerDTLS = 'dtls';
  /// Deliveries a client takes from its broker session at a time.
  cTakeBatch = 32;

type
  { Where a client of the gateway is: new, asking the will, authenticating, active,
    asleep, awake, lost. }
  TRALMQTTSNPeerState = (spsNew, spsWillTopic, spsWillMsg, spsAuth, spsActive, spsAsleep,
    spsAwake, spsLost);

  /// A transaction from the gateway to a client: one at a time.
  TRALMQTTSNOut = class
  public
    /// Delivery of the broker being sent.
    Delivery: TRALMQTTBrokerDelivery;
    /// Packet kind that answers it.
    Expect: TRALMQTTSNKind;
    /// Message identifier.
    MsgId: Word;
    /// Tick of the next resend.
    NextAt: Int64RAL;
    /// Encoded packet, sent again as it is.
    Packet: TBytes;
    /// A REGISTER of its topic goes first.
    Registering: boolean;
    /// Resends done.
    Retries: IntegerRAL;
    /// Topic identifier.
    TopicId: Word;

    destructor Destroy; override;
  end;

  /// One MQTT-SN client.
  TRALMQTTSNPeer = class
  public
    /// Address of the client.
    Address: TRALSocketAddress;
    /// Last data of the authentication exchange.
    AuthFinal: TBytes;
    /// Authentication method (2.0).
    AuthMethod: StringRAL;
    /// CONNECT asked for a new session.
    CleanStart: boolean;
    /// Client identifier.
    ClientID: StringRAL;
    /// Correlation byte of the CONNECT (2.0).
    Correlation: Byte;
    /// Delivery waiting for its answer.
    Current: TRALMQTTSNOut;
    /// DTLS session; nil on the plain port.
    DTLS: TRALDTLSSession;
    /// Session expiry, in seconds.
    Expiry: Cardinal;
    /// The client has a will.
    HasWill: boolean;
    /// Message identifiers in use.
    Ids: TRALMQTTPacketIds;
    /// QoS 2 identifiers received and not released.
    Incoming: TList;
    /// Keep alive, in milliseconds.
    KeepAliveMS: Int64RAL;
    /// Key of FPeers: address, port and socket.
    Key: string;
    /// Tick of the last datagram.
    LastReceived: Int64RAL;
    /// Largest datagram the client takes.
    MaxPacket: Word;
    /// Next topic identifier the gateway assigns; the ones below it are in use.
    NextTopicId: Word;
    /// Deliveries waiting their turn.
    Queue: TList;
    /// SCRAM exchange of the CONNECT (2.0).
    SCRAM: TRALMQTTSCRAMServer;
    /// It came through the DTLS port.
    Secure: boolean;
    /// Broker session of the client.
    Session: TRALMQTTBrokerSession;
    /// Sleep duration, in milliseconds.
    SleepMS: Int64RAL;
    /// Socket the client talks to.
    Socket: TRALSocket;
    /// Where the client is.
    State: TRALMQTTSNPeerState;
    { Topic names by identifier, both directions (index: id - 1), compared as
      bytes; capacity a power of two }
    TopicNames: array of StringRAL;
    /// First id of each bucket of the names' hash; 0: none. As long as TopicNames.
    TopicHeads: array of Word;
    /// Next id in the same bucket (index: id - 1); 0 ends it.
    TopicNext: array of Word;
    /// The white list trusted the address at the CONNECT (ReportLogin).
    Trusted: boolean;
    /// User the broker's authentication proved; empty: anonymous.
    User: StringRAL;
    /// MQTT-SN version of the client.
    Version: TRALMQTTSNVersion;
    /// Will message.
    WillData: TBytes;
    /// QoS of the will.
    WillQoS: Byte;
    /// Retain flag of the will.
    WillRetain: boolean;
    /// Topic of the will.
    WillTopic: StringRAL;

    constructor Create;
    destructor Destroy; override;

    /// Forgets every topic id (a new session).
    procedure ClearTopics;
    /// The id of a topic name for this client; 0 when it has none.
    function FindTopic(const AName: StringRAL): Word;
    /// Doubles the room of the topic table and files the ids again.
    procedure GrowTopics;
    { The id of a topic name for this client, made when new (ANew); 0 when it has
      none and the table holds AMax ids already (0: the 65534 an id can be) }
    function IdOf(const AName: StringRAL; AMax: IntegerRAL; out ANew: boolean): Word;
    /// The name of a normal topic id, or ''.
    function NameOf(AId: Word): StringRAL;
  end;

destructor TRALMQTTSNOut.Destroy;
begin
  FreeAndNil(Delivery);
  inherited Destroy;
end;

constructor TRALMQTTSNPeer.Create;
begin
  inherited Create;
  Ids := TRALMQTTPacketIds.Create;
  Incoming := TList.Create;
  Queue := TList.Create;
  NextTopicId := 1;
  LastReceived := RALMQTTNow;
end;

destructor TRALMQTTSNPeer.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to Queue.Count - 1 do
    TObject(Queue[vInt]).Free;
  FreeAndNil(Queue);
  FreeAndNil(Current);
  FreeAndNil(Incoming);
  FreeAndNil(Ids);
  FreeAndNil(DTLS);
  FreeAndNil(SCRAM);
  inherited Destroy;
end;

procedure TRALMQTTSNPeer.ClearTopics;
begin
  TopicNames := nil;
  TopicHeads := nil;
  TopicNext := nil;
  NextTopicId := 1;
end;

function TRALMQTTSNPeer.FindTopic(const AName: StringRAL): Word;
begin
  Result := 0;
  if TopicHeads = nil then
    Exit;
  Result := TopicHeads[RALKeyedHash(AName, False) and Cardinal(High(TopicHeads))];
  while (Result <> 0) and (TopicNames[Result - 1] <> AName) do
    Result := TopicNext[Result - 1];
end;

procedure TRALMQTTSNPeer.GrowTopics;
var
  vCap, vId: IntegerRAL;
  vBucket: Cardinal;
begin
  vCap := Length(TopicNames) * 2;
  if vCap = 0 then
    vCap := 16;
  SetLength(TopicNames, vCap);
  SetLength(TopicNext, vCap);
  SetLength(TopicHeads, vCap);
  FillChar(TopicHeads[0], vCap * SizeOf(Word), 0);
  for vId := 1 to NextTopicId - 1 do
  begin
    vBucket := RALKeyedHash(TopicNames[vId - 1], False) and Cardinal(vCap - 1);
    TopicNext[vId - 1] := TopicHeads[vBucket];
    TopicHeads[vBucket] := vId;
  end;
end;

function TRALMQTTSNPeer.IdOf(const AName: StringRAL; AMax: IntegerRAL; out ANew: boolean): Word;
var
  vBucket: Cardinal;
begin
  Result := FindTopic(AName);
  ANew := False;
  { ids are given once per session and never reused, so two names never share
    one: past the limit (or the last id) a new name gets none }
  if (Result <> 0) or (NextTopicId = $FFFF) or ((AMax > 0) and (NextTopicId > AMax)) then
    Exit;
  if NextTopicId > Length(TopicNames) then
    GrowTopics;
  ANew := True;
  Result := NextTopicId;
  Inc(NextTopicId);
  TopicNames[Result - 1] := AName;
  vBucket := RALKeyedHash(AName, False) and Cardinal(High(TopicHeads));
  TopicNext[Result - 1] := TopicHeads[vBucket];
  TopicHeads[vBucket] := Result;
end;

function TRALMQTTSNPeer.NameOf(AId: Word): StringRAL;
begin
  if (AId > 0) and (AId < NextTopicId) then
    Result := TopicNames[AId - 1]
  else
    Result := '';
end;

{ TRALMQTTSNGateway }

constructor TRALMQTTSNGateway.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAllowQoSMinusOne := True;
  FGatewayId := 1;
  FMaxClients := 1000;
  FMaxTopics := RALMQTTSNDefaultMaxTopics;
  FPort := RALMQTTSNPort;
  FPredefinedTopics := TStringList.Create;
  FRetryCount := 5;
  FRetryInterval := 10000;
  FVersions := [sv12, sv20];
end;

destructor TRALMQTTSNGateway.Destroy;
begin
  SetBroker(nil);
  BrokerStopped(nil);
  FreeAndNil(FPredefinedTopics);
  inherited Destroy;
end;

procedure TRALMQTTSNGateway.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FBroker) then
  begin
    BrokerStopped(nil);
    FBroker := nil;
  end;
end;

procedure TRALMQTTSNGateway.SetBroker(AValue: TRALMQTTBroker);
begin
  if FBroker = AValue then
    Exit;
  if FBroker <> nil then
  begin
    FBroker.RemoveExtension(Self);
    FBroker.RemoveFreeNotification(Self);
    BrokerStopped(FBroker);
  end;
  FBroker := AValue;
  if FBroker <> nil then
  begin
    FBroker.FreeNotification(Self);
    if not (csDesigning in ComponentState) then
      FBroker.AddExtension(Self);
  end;
end;

procedure TRALMQTTSNGateway.SetPredefinedTopics(AValue: TStrings);
begin
  FPredefinedTopics.Assign(AValue);
end;

procedure TRALMQTTSNGateway.BrokerStarting(ABroker: TRALMQTTBroker);
begin
  if (csDesigning in ComponentState) or (FThread <> nil) then
    Exit;
  if (FPort <= 0) and (FDTLSPort <= 0) then
    Exit;
  FThread := TRALMQTTSNGatewayThread.Create(Self);
end;

procedure TRALMQTTSNGateway.BrokerStopped(ABroker: TRALMQTTBroker);
var
  vThread: TRALMQTTSNGatewayThread;
begin
  vThread := FThread;
  FThread := nil;
  if vThread = nil then
    Exit;
  vThread.Terminate;
  vThread.Wake;
  vThread.WaitFor;
  vThread.Free;
end;

function TRALMQTTSNGateway.ClientCount: IntegerRAL;
begin
  if FThread = nil then
    Result := 0
  else
    Result := FThread.Count;
end;

{ Whether a CONNECT reads as 1.2: flags without the 2.0 bits, protocol id 1,
  and a client identifier of printable characters. The 1.2 protocol id sits
  where 2.0 puts its correlation id, so one byte cannot tell them apart; the
  2.0 fields after it (keep alive, expiry) are not a printable identifier }
function RALMQTTSNConnectIs12(const AData: TBytes; ABody: IntegerRAL): boolean;
var
  vInt, vLen: IntegerRAL;
begin
  Result := False;
  vLen := Length(AData) - (ABody + 4);
  if (vLen < 1) or (vLen > 23) then
    Exit;
  if ((AData[ABody] and $03) <> 0) or (AData[ABody + 1] <> $01) then
    Exit;
  for vInt := ABody + 4 to High(AData) do
    if (AData[vInt] < $21) or (AData[vInt] > $7E) then
      Exit;
  Result := True;
end;

{ TRALMQTTSNGatewayThread }

constructor TRALMQTTSNGatewayThread.Create(AGateway: TRALMQTTSNGateway);
var
  vVersion: TRALMQTTSNVersion;
begin
  FGateway := AGateway;
  FBroker := AGateway.Broker;
  FLock := TCriticalSection.Create;
  FPeers := TStringList.Create;
  FPeers.Sorted := True;
  FByClient := TRALMQTTStringList.Create;
  for vVersion := Low(TRALMQTTSNVersion) to High(TRALMQTTSNVersion) do
    FCodecs[vVersion] := RALMQTTSNNewCodec(vVersion);
  FWaker := TRALSocket.Create;
  FWaker.OpenUDP('127.0.0.1', 0, mifIPv4);
  RALResolve('127.0.0.1', FWaker.LocalPort, mifIPv4, FWakerAddress);
  try
    if AGateway.Port > 0 then
    begin
      FPlain := TRALSocket.Create;
      FPlain.OpenUDP('', AGateway.Port, mifIPv4);
      FPlain.EnableBroadcast;
    end;
    if AGateway.DTLSPort > 0 then
    begin
      FDTLSContext := FBroker.NewServerContext(True);
      FSecure := TRALSocket.Create;
      FSecure.OpenUDP('', AGateway.DTLSPort, mifIPv4);
    end;
  except
    FreeAndNil(FPlain);
    FreeAndNil(FSecure);
    FreeAndNil(FDTLSContext);
    raise;
  end;
  inherited Create(False);
end;

destructor TRALMQTTSNGatewayThread.Destroy;
var
  vInt: IntegerRAL;
  vVersion: TRALMQTTSNVersion;
begin
  { the sessions stay in the broker, which must not wake this thread once it is
    freed: each is let go (no will), as when its client is lost }
  for vInt := 0 to FPeers.Count - 1 do
  begin
    if TRALMQTTSNPeer(FPeers.Objects[vInt]).Session <> nil then
      Lost(FPeers.Objects[vInt], False);
    FPeers.Objects[vInt].Free;
  end;
  FreeAndNil(FPeers);
  FreeAndNil(FByClient);
  for vVersion := Low(TRALMQTTSNVersion) to High(TRALMQTTSNVersion) do
    FreeAndNil(FCodecs[vVersion]);
  FreeAndNil(FPlain);
  FreeAndNil(FSecure);
  FreeAndNil(FWaker);
  FreeAndNil(FDTLSContext);
  FreeAndNil(FLock);
  inherited Destroy;
end;

function TRALMQTTSNGatewayThread.Count: IntegerRAL;
begin
  FLock.Acquire;
  try
    Result := FByClient.Count;
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTSNGatewayThread.Wake;
var
  vByte: Byte;
begin
  if RALAtomicInc(FWakePending) > 1 then
    Exit;
  vByte := 1;
  try
    FWaker.SendTo(vByte, 1, FWakerAddress);
  except
    // the 100 ms slice covers it
  end;
end;

procedure TRALMQTTSNGatewayThread.WakeSession(Sender: TObject);
begin
  // under the broker's lock: only a wake, the thread takes the messages
  Wake;
end;

function TRALMQTTSNGatewayThread.HasRoom: boolean;
begin
  Result := FPeers.Count div 2 < FGateway.MaxClients;
end;

function TRALMQTTSNGatewayThread.PeerOf(ASocket: TRALSocket;
  const AAddress: TRALSocketAddress; ASecure: boolean; ACreate: boolean): TObject;
var
  vKey: string;
  vIndex: IntegerRAL;
  vPeer: TRALMQTTSNPeer;
begin
  vKey := string(RALAddressText(AAddress)) + '|' + IntToStr(RALAddressPort(AAddress)) +
    '|' + IntToStr(Ord(ASecure));
  vIndex := FPeers.IndexOf(vKey);
  if vIndex >= 0 then
  begin
    Result := FPeers.Objects[vIndex];
    Exit;
  end;
  Result := nil;
  if not ACreate then
    Exit;
  vPeer := TRALMQTTSNPeer.Create;
  vPeer.Address := AAddress;
  vPeer.Key := vKey;
  vPeer.Socket := ASocket;
  vPeer.Secure := ASecure;
  FPeers.AddObject(vKey, vPeer);
  Result := vPeer;
end;

procedure TRALMQTTSNGatewayThread.SendTo(ASocket: TRALSocket;
  const AAddress: TRALSocketAddress; APacket: TRALMQTTSNPacket; AVersion: TRALMQTTSNVersion);
var
  vData: TBytes;
begin
  vData := FCodecs[AVersion].Encode(APacket);
  ASocket.SendTo(vData[0], Length(vData), AAddress);
end;

procedure TRALMQTTSNGatewayThread.Send(APeer: TObject; APacket: TRALMQTTSNPacket);
var
  vPeer: TRALMQTTSNPeer;
  vData: TBytes;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  if APacket = nil then
    vData := vPeer.Current.Packet
  else
    vData := FCodecs[vPeer.Version].Encode(APacket);
  {$IFDEF SNTRACE}if APacket <> nil then WriteLn('GW> ', RALMQTTSNKindName(APacket.Kind), ' id=', APacket.MsgId, ' tid=', APacket.TopicId) else WriteLn('GW> current ', Length(vData));{$ENDIF}
  if vPeer.DTLS <> nil then
    vData := vPeer.DTLS.Seal(vData);
  if vData <> nil then
    vPeer.Socket.SendTo(vData[0], Length(vData), vPeer.Address);
end;

procedure TRALMQTTSNGatewayThread.Execute;
var
  vPoll: TRALPollItems;
  vCount: IntegerRAL;
  vBuf: array[0..15] of Byte;
  vFrom: TRALSocketAddress;
begin
  while not Terminated do
  begin
    SetLength(vPoll, 3);
    vCount := 0;
    vPoll[vCount].Handle := FWaker.Handle;
    vPoll[vCount].Events := RALPollIn;
    Inc(vCount);
    if FPlain <> nil then
    begin
      vPoll[vCount].Handle := FPlain.Handle;
      vPoll[vCount].Events := RALPollIn;
      Inc(vCount);
    end;
    if FSecure <> nil then
    begin
      vPoll[vCount].Handle := FSecure.Handle;
      vPoll[vCount].Events := RALPollIn;
      Inc(vCount);
    end;
    try
      RALPoll(vPoll, vCount, 100);
    except
      Sleep(10);
    end;
    if (vPoll[0].Returned and RALPollIn) <> 0 then
    begin
      FWakePending := 0;
      while FWaker.ReceiveFrom(vBuf, SizeOf(vBuf), vFrom) > 0 do
        ;
    end;
    try
      if FPlain <> nil then
        Receive(FPlain, False);
      if FSecure <> nil then
        Receive(FSecure, True);
      Timers;
    except
      // one client's trouble never stops the gateway
    end;
  end;
end;

procedure TRALMQTTSNGatewayThread.Receive(ASocket: TRALSocket; ASecure: boolean);
var
  vBuf: array[0..65535] of Byte;
  vFrom: TRALSocketAddress;
  vRes, vInt: IntegerRAL;
  vData, vOut: TBytes;
  vPeer: TRALMQTTSNPeer;
  vPlain: TList;
  vSession: TRALDTLSSession;
  vKey: StringRAL;
begin
  repeat
    vRes := ASocket.ReceiveFrom(vBuf, SizeOf(vBuf), vFrom);
    if vRes <= 0 then
      Exit;
    SetLength(vData, vRes);
    Move(vBuf[0], vData[0], vRes);
    if not ASecure then
    begin
      vPeer := TRALMQTTSNPeer(PeerOf(ASocket, vFrom, False, False));
      try
        Process(ASocket, vFrom, False, vPeer, vData);
      except
        // a broken datagram is dropped, as the network might have
      end;
      Continue;
    end;
    // DTLS: the session of this address undoes it
    vPeer := TRALMQTTSNPeer(PeerOf(ASocket, vFrom, True, False));
    if vPeer = nil then
    begin
      { a new address: nothing is kept for it until its ClientHello comes
        back with the cookie of the HelloVerifyRequest (a forged source never
        sees it), so a flood of forged datagrams costs no state and gets a
        few bytes back, never the certificate chain }
      vKey := RALAddressText(vFrom) + '|' + StringRAL(IntToStr(RALAddressPort(vFrom)));
      try
        vSession := FDTLSContext.DTLSListen(vData, vKey, vOut);
      except
        vSession := nil;
        vOut := nil;
      end;
      if vOut <> nil then
        ASocket.SendTo(vOut[0], Length(vOut), vFrom);
      if vSession = nil then
        Continue;
      { the cookie proved the source: now the server's address lists judge it,
        and a record is kept only while there is room }
      if (FBroker.ValidateAddress(RALAddressText(vFrom), RALAddressPort(vFrom)) <> MQTTRC_Success) or
         not HasRoom then
      begin
        vSession.Free;
        Continue;
      end;
      FLock.Acquire;
      try
        vPeer := TRALMQTTSNPeer(PeerOf(ASocket, vFrom, True, True));
      finally
        FLock.Release;
      end;
      vPeer.DTLS := vSession;
      vData := nil; // the ClientHello is in the session already
    end;
    vPlain := TList.Create;
    try
      try
        vPeer.DTLS.Feed(vData, vPlain);
      except
        // a handshake gone wrong starts over at the next datagram
        FreeAndNil(vPeer.DTLS);
        vPeer.DTLS := TRALDTLSSession.Create(FDTLSContext, True, '',
          RALAddressText(vFrom) + '|' + StringRAL(IntToStr(RALAddressPort(vFrom))));
      end;
      vOut := vPeer.DTLS.TakeOutput;
      if vOut <> nil then
        ASocket.SendTo(vOut[0], Length(vOut), vFrom);
      for vInt := 0 to vPlain.Count - 1 do
        try
          Process(ASocket, vFrom, True, vPeer, TRALDTLSPlain(vPlain[vInt]).Data);
        except
          // dropped
        end;
    finally
      for vInt := 0 to vPlain.Count - 1 do
        TObject(vPlain[vInt]).Free;
      vPlain.Free;
    end;
  until False;
end;

procedure TRALMQTTSNGatewayThread.Process(ASocket: TRALSocket;
  const AFrom: TRALSocketAddress; ASecure: boolean; APeer: TObject; const AData: TBytes);
var
  vPeer: TRALMQTTSNPeer;
  vPacket, vOuter, vReply: TRALMQTTSNPacket;
  vVersion: TRALMQTTSNVersion;
  vBody: IntegerRAL;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  { a known client speaks its version; for another, a CONNECT says it,
    PUBLISH WITHOUT SESSION is 2.0, the rest is read as 1.2 }
  vBody := 2;
  if (Length(AData) > 0) and (AData[0] = 1) then
    vBody := 4;
  if (vPeer <> nil) and (vPeer.State <> spsNew) and
     not ((vPeer.State = spsLost) and (Length(AData) > vBody) and (AData[vBody - 1] = $04)) then
    vVersion := vPeer.Version
  else if FGateway.Versions = [sv12] then
    vVersion := sv12
  else if FGateway.Versions = [sv20] then
    vVersion := sv20
  else if (Length(AData) > vBody) and (AData[vBody - 1] = $04) then
  begin
    if RALMQTTSNConnectIs12(AData, vBody) then
      vVersion := sv12
    else
      vVersion := sv20;
  end
  else if (Length(AData) > vBody) and (AData[vBody - 1] = $11) then
    vVersion := sv20
  else
    vVersion := sv12;
  vPacket := FCodecs[vVersion].Decode(AData);
  try
    if vPacket.Kind = snkENCAPSULATED then
    begin
      vOuter := vPacket;
      vPacket := nil;
      try
        vPacket := FCodecs[vVersion].Decode(vOuter.Inner);
      finally
        vOuter.Free;
      end;
    end;
    // what needs no client: discovery and QoS -1
    if vPacket.Kind = snkSEARCHGW then
    begin
      vReply := TRALMQTTSNPacket.Create(snkGWINFO);
      try
        vReply.GwId := FGateway.GatewayId;
        SendTo(ASocket, AFrom, vReply, vVersion);
      finally
        vReply.Free;
      end;
      Exit;
    end;
    if (vPacket.Kind = snkPUBLISHWOS) or ((vPacket.Kind = snkPUBLISH) and (vPacket.QoS < 0)) then
    begin
      Anonymous(AFrom, vPacket);
      Exit;
    end;
    if vPeer = nil then
    begin
      if (vPacket.Kind <> snkCONNECT) or not (vVersion in FGateway.Versions) then
        Exit; // nobody connected from there
      // the address lists and flood of the server, and room for one more record
      if (FBroker.ValidateAddress(RALAddressText(AFrom), RALAddressPort(AFrom)) <> 0) or
         not HasRoom then
        Exit;
      FLock.Acquire;
      try
        vPeer := TRALMQTTSNPeer(PeerOf(ASocket, AFrom, ASecure, True));
      finally
        FLock.Release;
      end;
    end;
    if vPacket.Kind = snkCONNECT then
      vPeer.Version := vVersion;
    vPeer.LastReceived := RALMQTTNow;
    Handle(vPeer, vPacket);
  finally
    vPacket.Free;
  end;
end;

procedure TRALMQTTSNGatewayThread.Reply(APeer: TObject; AKind: TRALMQTTSNKind;
  AMsgId: Word; ACode: Byte; ATopicId: Word);
var
  vReply: TRALMQTTSNPacket;
begin
  vReply := TRALMQTTSNPacket.Create(AKind);
  try
    vReply.MsgId := AMsgId;
    vReply.ReturnCode := ACode;
    vReply.TopicId := ATopicId;
    vReply.HasReason := ACode <> 0;
    Send(APeer, vReply);
  finally
    vReply.Free;
  end;
end;

{ the name of a topic a client used: an id it registered, a predefined one,
  two characters, or the name itself (2.0) }
function TRALMQTTSNGatewayThread.TopicOf(APeer: TObject; AType: TRALMQTTSNTopicType;
  AId: Word; const AName: StringRAL): StringRAL;
begin
  case AType of
    sttShort:
      Result := RALMQTTSNShortName(AId);
    sttPredefined:
      Result := StringRAL(FGateway.PredefinedTopics.Values[IntToStr(AId)]);
    sttLong:
      Result := AName;
  else
    if APeer <> nil then
      Result := TRALMQTTSNPeer(APeer).NameOf(AId)
    else
      Result := '';
  end;
end;

procedure TRALMQTTSNGatewayThread.Handle(APeer: TObject; APacket: TRALMQTTSNPacket);
var
  vPeer: TRALMQTTSNPeer;
  vNew, vDone: boolean;
  vReply: TRALMQTTSNPacket;
  vName: StringRAL;
  vIndex: IntegerRAL;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  {$IFDEF SNTRACE}WriteLn('GW< ', RALMQTTSNKindName(APacket.Kind), ' id=', APacket.MsgId, ' tid=', APacket.TopicId, ' rc=', APacket.ReturnCode, ' st=', Ord(vPeer.State));{$ENDIF}
  { a client the gateway gave up on, still talking: a DISCONNECT tells it to
    connect again (its session, when it has one, waits on the broker) }
  if (vPeer.State = spsLost) and not (APacket.Kind in [snkCONNECT, snkDISCONNECT]) then
  begin
    vReply := TRALMQTTSNPacket.Create(snkDISCONNECT);
    try
      Send(vPeer, vReply);
    finally
      vReply.Free;
    end;
    Exit;
  end;
  // before the CONNECT is over, only its own steps
  if (vPeer.State in [spsNew, spsWillTopic, spsWillMsg, spsAuth]) and
     not (APacket.Kind in [snkCONNECT, snkWILLTOPIC, snkWILLMSG, snkAUTH, snkDISCONNECT]) then
    Exit;
  case APacket.Kind of
    snkCONNECT:
      Connect_(vPeer, APacket);
    snkWILLTOPIC:
      if vPeer.State = spsWillTopic then
      begin
        vPeer.WillTopic := APacket.WillTopic;
        vPeer.WillQoS := APacket.WillQoS;
        vPeer.WillRetain := APacket.WillRetain;
        vPeer.HasWill := APacket.WillTopic <> '';
        vPeer.State := spsWillMsg;
        vReply := TRALMQTTSNPacket.Create(snkWILLMSGREQ);
        try
          Send(vPeer, vReply);
        finally
          vReply.Free;
        end;
      end;
    snkWILLMSG:
      if vPeer.State = spsWillMsg then
      begin
        vPeer.WillData := APacket.WillData;
        FinishConnect(vPeer);
      end;
    snkAUTH:
      if (vPeer.State = spsAuth) and (vPeer.SCRAM <> nil) and
         (APacket.ReturnCode = MQTTRC_ContinueAuthentication) then
      begin
        vReply := TRALMQTTSNPacket.Create(snkAUTH);
        try
          vReply.AuthMethod := vPeer.AuthMethod;
          vDone := False;
          try
            vReply.AuthData := vPeer.SCRAM.Step(APacket.AuthData);
            vDone := True;
          except
            // a broken message ends the exchange as a wrong proof does
          end;
          // a SCRAM proof was judged: brute force counts it as it counts a password
          if vPeer.SCRAM.Done then
            FBroker.ReportLogin(RALAddressText(vPeer.Address), RALAddressPort(vPeer.Address),
              vPeer.Trusted, vPeer.SCRAM.Accepted);
          if vDone and not vPeer.SCRAM.Done then
          begin
            vReply.ReturnCode := MQTTRC_ContinueAuthentication;
            Send(vPeer, vReply);
          end
          else if vDone and vPeer.SCRAM.Accepted then
          begin
            // the user is the one SCRAM proved; the server-final message goes in the CONNACK
            vPeer.User := vPeer.SCRAM.UserName;
            vPeer.AuthFinal := vReply.AuthData;
            FinishConnect(vPeer);
          end
          else
            Refuse(vPeer, MQTTRC_NotAuthorized);
        finally
          vReply.Free;
        end;
      end;
    snkREGISTER:
    begin
      // the client asks an id for a name
      vReply := TRALMQTTSNPacket.Create(snkREGACK);
      try
        vReply.MsgId := APacket.MsgId;
        vReply.CorrelationId := APacket.CorrelationId;
        if RALMQTTValidTopicName(APacket.TopicName) then
        begin
          vReply.TopicId := vPeer.IdOf(APacket.TopicName, FGateway.MaxTopics, vNew);
          // the client's table is full
          if vReply.TopicId = 0 then
          begin
            if vPeer.Version = sv12 then
              vReply.ReturnCode := MQTTSN_Congestion
            else
              vReply.ReturnCode := MQTTSN_CongestionCode;
          end;
        end
        else if vPeer.Version = sv12 then
          vReply.ReturnCode := MQTTSN_NotSupported
        else
          vReply.ReturnCode := MQTTRC_TopicNameInvalid;
        Send(vPeer, vReply);
      finally
        vReply.Free;
      end;
    end;
    snkPUBLISH:
      Publish_(vPeer, APacket);
    snkPUBREL:
    begin
      vIndex := vPeer.Incoming.IndexOf(Pointer(NativeUInt(APacket.MsgId)));
      if vIndex >= 0 then
        vPeer.Incoming.Delete(vIndex);
      Reply(vPeer, snkPUBCOMP, APacket.MsgId, 0);
    end;
    snkPUBACK, snkPUBREC, snkPUBCOMP, snkREGACK:
      Acked(vPeer, APacket);
    snkSUBSCRIBE:
      Subscribe_(vPeer, APacket);
    snkUNSUBSCRIBE:
    begin
      vName := TopicOf(vPeer, APacket.TopicType, APacket.TopicId, APacket.TopicName);
      if (APacket.TopicType = sttNormal) and (vPeer.Version = sv12) then
        vName := APacket.TopicName;
      if (vName <> '') and (vPeer.Session <> nil) then
        FBroker.UnsubscribeSession(vPeer.Session, vName);
      Reply(vPeer, snkUNSUBACK, APacket.MsgId, 0);
    end;
    snkPINGREQ:
    begin
      if (APacket.ClientID <> '') and (vPeer.State = spsAsleep) then
      begin
        // awake: what waited goes now, the PINGRESP after it
        vPeer.State := spsAwake;
        Pump(vPeer);
        Exit;
      end;
      vReply := TRALMQTTSNPacket.Create(snkPINGRESP);
      try
        vReply.CorrelationId := APacket.CorrelationId;
        Send(vPeer, vReply);
      finally
        vReply.Free;
      end;
    end;
    snkDISCONNECT:
    begin
      vReply := TRALMQTTSNPacket.Create(snkDISCONNECT);
      try
        Send(vPeer, vReply);
      finally
        vReply.Free;
      end;
      if APacket.HasDuration and ((vPeer.Version = sv12) and (APacket.Duration > 0) or
         (vPeer.Version = sv20) and (APacket.SessionExpiry > 0)) then
      begin
        // asleep: the session stays and keeps what comes
        vPeer.State := spsAsleep;
        if vPeer.Version = sv12 then
          vPeer.SleepMS := Int64RAL(APacket.Duration) * 1000
        else
          vPeer.SleepMS := Int64RAL(APacket.SessionExpiry) * 1000;
        Exit;
      end;
      // a normal end: no will [MQTT-3.14.4-3 by analogy, 1.2 6.14]
      vPeer.HasWill := False;
      Lost(vPeer, False);
    end;
    snkWILLTOPICUPD:
    begin
      vPeer.WillTopic := APacket.WillTopic;
      vPeer.WillQoS := APacket.WillQoS;
      vPeer.WillRetain := APacket.WillRetain;
      vPeer.HasWill := APacket.WillTopic <> '';
      Reply(vPeer, snkWILLTOPICRESP, 0, 0);
    end;
    snkWILLMSGUPD:
    begin
      vPeer.WillData := APacket.WillData;
      Reply(vPeer, snkWILLMSGRESP, 0, 0);
    end;
  end;
end;

procedure TRALMQTTSNGatewayThread.Connect_(APeer: TObject; APacket: TRALMQTTSNPacket);
var
  vPeer: TRALMQTTSNPeer;
  vReply: TRALMQTTSNPacket;
  vCode: Byte;
  vEnhanced, vDone: boolean;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  { a client that restarted on the same address: its former connection ends
    here, so its session is let go and no record of an old identifier stays
    pointing at it }
  Lost(vPeer, False);
  vPeer.Correlation := APacket.CorrelationId;
  if (APacket.ClientID = '') and (vPeer.Version = sv12) then
  begin
    Refuse(vPeer, MQTTRC_ClientIdNotValid);
    Exit;
  end;
  if FByClient.Count >= FGateway.MaxClients then
  begin
    Refuse(vPeer, MQTTSN_CongestionCode);
    Exit;
  end;
  if APacket.CleanStart then
    vPeer.Incoming.Clear;
  vPeer.ClientID := APacket.ClientID;
  if vPeer.ClientID = '' then
    vPeer.ClientID := 'ralsn-' + RALMQTTRandomId(10);
  vPeer.CleanStart := APacket.CleanStart;
  if vPeer.Version = sv12 then
  begin
    vPeer.KeepAliveMS := Int64RAL(APacket.Duration) * 1000;
    // 1.2 keeps a session unless Clean Session; the broker's own expiry rules
    if APacket.CleanStart then
      vPeer.Expiry := 0
    else
      vPeer.Expiry := $FFFFFFFF;
  end
  else
  begin
    vPeer.KeepAliveMS := Int64RAL(APacket.KeepAlive) * 1000;
    vPeer.Expiry := APacket.SessionExpiry;
    vPeer.MaxPacket := APacket.MaxPacketSize;
  end;
  { who the client is, judged as the broker judges a CONNECT: before anything is
    asked or kept. A 2.0 Auth Method other than PLAIN is a SCRAM exchange, which
    proves the user at its end }
  vEnhanced := (vPeer.Version = sv20) and APacket.HasAuth and
    (APacket.AuthMethod <> RALMQTTSNAuthPlain);
  FreeAndNil(vPeer.SCRAM);
  if vEnhanced then
  begin
    vPeer.SCRAM := FBroker.NewSCRAMServer(APacket.AuthMethod);
    vPeer.AuthMethod := APacket.AuthMethod;
    if vPeer.SCRAM = nil then
    begin
      Refuse(vPeer, MQTTRC_BadAuthMethod);
      Exit;
    end;
  end;
  vCode := Login(vPeer, APacket, vEnhanced);
  if vCode <> MQTTRC_Success then
  begin
    Refuse(vPeer, vCode);
    Exit;
  end;
  vPeer.HasWill := APacket.Will;
  if APacket.Will and (vPeer.Version = sv12) then
  begin
    // 1.2 asks for the will a part at a time
    vPeer.State := spsWillTopic;
    vReply := TRALMQTTSNPacket.Create(snkWILLTOPICREQ);
    try
      Send(vPeer, vReply);
    finally
      vReply.Free;
    end;
    Exit;
  end;
  if APacket.Will then
  begin
    vPeer.WillTopic := TopicOf(vPeer, APacket.WillTopicType, APacket.WillTopicId, APacket.WillTopic);
    vPeer.WillQoS := APacket.WillQoS;
    vPeer.WillRetain := APacket.WillRetain;
    vPeer.WillData := APacket.WillData;
  end;
  if vEnhanced then
  begin
    // 2.0 enhanced authentication: SCRAM of the broker
    vReply := TRALMQTTSNPacket.Create(snkAUTH);
    try
      vReply.ReturnCode := MQTTRC_ContinueAuthentication;
      vReply.AuthMethod := APacket.AuthMethod;
      vDone := False;
      try
        vReply.AuthData := vPeer.SCRAM.Step(APacket.AuthData);
        vDone := True;
      except
        // a client-first message SCRAM cannot read
      end;
      if not vDone then
      begin
        Refuse(vPeer, MQTTRC_NotAuthorized);
        Exit;
      end;
      vPeer.State := spsAuth;
      Send(vPeer, vReply);
    finally
      vReply.Free;
    end;
    Exit;
  end;
  FinishConnect(vPeer);
end;

function TRALMQTTSNGatewayThread.Login(APeer: TObject; APacket: TRALMQTTSNPacket;
  AEnhanced: boolean): Byte;
var
  vPeer: TRALMQTTSNPeer;
  vConnect: TRALMQTTConnectPacket;
  vUser, vListener: StringRAL;
  vPassword: TBytes;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  vPeer.User := '';
  vConnect := TRALMQTTConnectPacket.Create;
  try
    if vPeer.Version = sv12 then
      vConnect.Version := mv311
    else
      vConnect.Version := mv50;
    vConnect.ClientID := vPeer.ClientID;
    vConnect.CleanStart := vPeer.CleanStart;
    vConnect.KeepAlive := Word(vPeer.KeepAliveMS div 1000);
    // PLAIN carries what a CONNECT carries in its user name and password
    if APacket.HasAuth and not AEnhanced then
    begin
      if not RALMQTTSNReadPlain(APacket.AuthData, vUser, vPassword) then
      begin
        Result := MQTTRC_BadUserNameOrPassword;
        Exit;
      end;
      vConnect.UserName := vUser;
      vConnect.Password := vPassword;
    end;
    if vPeer.Secure then
      vListener := cListenerDTLS
    else
      vListener := cListenerUDP;
    { a plain datagram proves no source: a wrong password there tells brute force
      nothing (a forged source would block the address it names); the DTLS
      cookie proved the source, and SCRAM is reported by ReportLogin }
    Result := FBroker.LoginClient(RALAddressText(vPeer.Address), RALAddressPort(vPeer.Address),
      vListener, vConnect, AEnhanced, vPeer.User, vPeer.Trusted, vPeer.Secure);
  finally
    vConnect.Free;
  end;
end;

procedure TRALMQTTSNGatewayThread.Refuse(APeer: TObject; ACode: Byte);
var
  vPeer: TRALMQTTSNPeer;
  vReply: TRALMQTTSNPacket;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  vReply := TRALMQTTSNPacket.Create(snkCONNACK);
  try
    vReply.ReturnCode := ACode;
    // 1.2 knows only congestion and not supported
    if vPeer.Version = sv12 then
    begin
      if ACode in [MQTTSN_CongestionCode, MQTTRC_ServerBusy, MQTTRC_ConnectionRateExceeded,
         MQTTRC_QuotaExceeded] then
        vReply.ReturnCode := MQTTSN_Congestion
      else
        vReply.ReturnCode := MQTTSN_NotSupported;
    end;
    vReply.CorrelationId := vPeer.Correlation;
    Send(vPeer, vReply);
  finally
    vReply.Free;
  end;
  FreeAndNil(vPeer.SCRAM);
  vPeer.State := spsLost;
  { a refused client keeps no record past the next pass of Timers (its lost
    records wait 5 s after the last datagram): CONNECTs of forged sources,
    refused, do not fill the room of new clients (HasRoom) }
  vPeer.LastReceived := 0;
end;

procedure TRALMQTTSNGatewayThread.TakenOver(APeer: TObject);
var
  vReply: TRALMQTTSNPacket;
begin
  // [MQTT-3.1.4-3]: the one taken over is told (2.0: Session taken over) and let go
  vReply := TRALMQTTSNPacket.Create(snkDISCONNECT);
  try
    if TRALMQTTSNPeer(APeer).Version = sv20 then
    begin
      vReply.HasReason := True;
      vReply.ReturnCode := MQTTRC_SessionTakenOver;
    end;
    Send(APeer, vReply);
  finally
    vReply.Free;
  end;
  Lost(APeer, False);
end;

procedure TRALMQTTSNGatewayThread.FinishConnect(APeer: TObject);
var
  vPeer, vOld: TRALMQTTSNPeer;
  vIndex: IntegerRAL;
  vPresent: boolean;
  vReply: TRALMQTTSNPacket;
  vCode: Byte;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  { the identifier on a client of another address: its user takes it over (the
    old one is told and lets the session go), another user is refused and the
    old one stays }
  vOld := nil;
  vIndex := FByClient.IndexOf(string(vPeer.ClientID));
  if vIndex >= 0 then
    vOld := TRALMQTTSNPeer(FByClient.Objects[vIndex]);
  if (vOld <> nil) and (vOld <> vPeer) then
  begin
    if vOld.User <> vPeer.User then
    begin
      Refuse(vPeer, MQTTRC_ClientIdNotValid);
      Exit;
    end;
    TakenOver(vOld);
  end;
  vPeer.Session := FBroker.AttachSession(vPeer.ClientID, vPeer.CleanStart, vPeer.Expiry,
    vPresent, vPeer.User, vCode);
  if vPeer.Session = nil then
  begin
    // the identifier belongs to the session of another user, or no session fits
    Refuse(vPeer, vCode);
    Exit;
  end;
  FBroker.SetExternal(vPeer.Session, {$IFDEF FPC}@{$ENDIF}WakeSession);
  if not vPresent then
    vPeer.ClearTopics;
  FLock.Acquire;
  try
    if FByClient.IndexOf(string(vPeer.ClientID)) < 0 then
      FByClient.AddObject(string(vPeer.ClientID), vPeer);
  finally
    FLock.Release;
  end;
  vPeer.State := spsActive;
  {$IFDEF SNTRACE}WriteLn('GW connected ', vPeer.ClientID, ' ', vPeer.Key);{$ENDIF}
  vReply := TRALMQTTSNPacket.Create(snkCONNACK);
  try
    vReply.ReturnCode := 0;
    vReply.CorrelationId := vPeer.Correlation;
    vReply.SessionPresent := vPresent;
    vReply.SessionExpiry := 0;
    if vPeer.SCRAM <> nil then
    begin
      vReply.HasAuth := True;
      vReply.AuthMethod := vPeer.AuthMethod;
      vReply.AuthData := vPeer.AuthFinal;
      FreeAndNil(vPeer.SCRAM);
    end;
    Send(vPeer, vReply);
  finally
    vReply.Free;
  end;
  Pump(vPeer);
end;

procedure TRALMQTTSNGatewayThread.Anonymous(const AFrom: TRALSocketAddress;
  APacket: TRALMQTTSNPacket);
var
  vName: StringRAL;
begin
  { QoS -1: predefined or two-character topics (2.0 also a name); no answer, so a
    refusal has nobody to tell. Nothing proves the source: only the address lists
    judge it (a flood or rate limit would count a forged source against the
    address it names), the permissions judge QoSMinusOneUser, never the broker's
    own identity }
  if not FGateway.AllowQoSMinusOne then
    Exit;
  vName := TopicOf(nil, APacket.TopicType, APacket.TopicId, APacket.TopicName);
  if (vName = '') or not RALMQTTValidTopicName(vName) then
    Exit;
  if FBroker.ValidateListedAddress(RALAddressText(AFrom), RALAddressPort(AFrom)) <> MQTTRC_Success then
    Exit;
  FBroker.PublishAs(FGateway.QoSMinusOneUser, vName, APacket.Data, mqQoS0, APacket.Retain);
end;

procedure TRALMQTTSNGatewayThread.Publish_(APeer: TObject; APacket: TRALMQTTSNPacket);
var
  vPeer: TRALMQTTSNPeer;
  vName: StringRAL;
  vCode: Byte;
  vDuplicate: boolean;
  vQoS: TRALMQTTQoS;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  vName := TopicOf(vPeer, APacket.TopicType, APacket.TopicId, APacket.TopicName);
  if vName = '' then
  begin
    // an id this client never registered
    if vPeer.Version = sv12 then
      Reply(vPeer, snkPUBACK, APacket.MsgId, MQTTSN_InvalidTopicId, APacket.TopicId)
    else
      Reply(vPeer, snkPUBACK, APacket.MsgId, MQTTSN_UnknownTopicAlias, APacket.TopicId);
    Exit;
  end;
  vDuplicate := (APacket.QoS = 2) and
    (vPeer.Incoming.IndexOf(Pointer(NativeUInt(APacket.MsgId))) >= 0);
  vCode := 0;
  if not vDuplicate then
  begin
    vQoS := TRALMQTTQoS(APacket.QoS);
    vCode := FBroker.PublishFrom(vPeer.Session, vName, APacket.Data, vQoS, APacket.Retain);
    if (vCode >= $80) and (vPeer.Version = sv12) then
      vCode := MQTTSN_NotSupported;
    if (APacket.QoS = 2) and (vCode = 0) then
      vPeer.Incoming.Add(Pointer(NativeUInt(APacket.MsgId)));
  end;
  case APacket.QoS of
    1: Reply(vPeer, snkPUBACK, APacket.MsgId, vCode, APacket.TopicId);
    2:
      if vCode = 0 then
        Reply(vPeer, snkPUBREC, APacket.MsgId, 0)
      else
        Reply(vPeer, snkPUBACK, APacket.MsgId, vCode, APacket.TopicId);
  else
    // QoS 0: only a refusal is answered
    if vCode <> 0 then
      Reply(vPeer, snkPUBACK, APacket.MsgId, vCode, APacket.TopicId);
  end;
end;

procedure TRALMQTTSNGatewayThread.Subscribe_(APeer: TObject; APacket: TRALMQTTSNPacket);
var
  vPeer: TRALMQTTSNPeer;
  vName: StringRAL;
  vCode: Byte;
  vReply: TRALMQTTSNPacket;
  vNew, vFull: boolean;
  vId: Word;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  if (APacket.TopicType = sttNormal) and (vPeer.Version = sv12) then
    vName := APacket.TopicName
  else
    vName := TopicOf(vPeer, APacket.TopicType, APacket.TopicId, APacket.TopicName);
  { a name without wildcards gets its id now; with the table full, 2.0 is sent
    the name, while 1.2 could get nothing, so its subscription is refused }
  vId := 0;
  vFull := (vName <> '') and (APacket.TopicType in [sttNormal, sttLong]) and
    not RALMQTTHasWildcard(vName);
  if vFull then
    vId := vPeer.IdOf(vName, FGateway.MaxTopics, vNew);
  vFull := vFull and (vId = 0) and (vPeer.Version = sv12);
  vReply := TRALMQTTSNPacket.Create(snkSUBACK);
  try
    vReply.MsgId := APacket.MsgId;
    vReply.TopicType := APacket.TopicType;
    if vName = '' then
      vCode := $80
    else if vFull then
      vCode := MQTTSN_CongestionCode
    else
      vCode := FBroker.SubscribeSession(vPeer.Session, vName, TRALMQTTQoS(APacket.QoS and 3));
    if vCode < $80 then
    begin
      // 1.2: accepted, with the QoS in the flags; 2.0: the code is the QoS
      vReply.QoS := vCode;
      if vPeer.Version = sv12 then
        vReply.ReturnCode := 0
      else
        vReply.ReturnCode := vCode;
      // a name gets its id; a filter (or a 2.0 name past the table) gets 0x0000
      if APacket.TopicType in [sttPredefined, sttShort] then
        vReply.TopicId := APacket.TopicId
      else if vId <> 0 then
      begin
        vReply.TopicId := vId;
        vReply.TopicType := sttNormal;
      end;
    end
    else if vPeer.Version = sv12 then
    begin
      vReply.QoS := 0;
      if vName = '' then
        vReply.ReturnCode := MQTTSN_InvalidTopicId
      else if vFull then
        vReply.ReturnCode := MQTTSN_Congestion
      else
        vReply.ReturnCode := MQTTSN_NotSupported;
    end
    else
      vReply.ReturnCode := vCode;
    Send(vPeer, vReply);
  finally
    vReply.Free;
  end;
  // retained messages the subscription brought go out after the SUBACK
  Pump(vPeer);
end;

{ the next message to the client, when it may take one: one transaction at a
  time, a REGISTER first when its topic has no id for the client }
procedure TRALMQTTSNGatewayThread.Pump(APeer: TObject);
var
  vPeer: TRALMQTTSNPeer;
  vDelivery: TRALMQTTBrokerDelivery;
  vOut: TRALMQTTSNOut;
  vPacket: TRALMQTTSNPacket;
  vName: StringRAL;
  vNew: boolean;
  vId: Word;
  vType: TRALMQTTSNTopicType;
  vInt: IntegerRAL;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  if not (vPeer.State in [spsActive, spsAwake]) or (vPeer.Session = nil) then
    Exit;
  while vPeer.Current = nil do
  begin
    { what the broker keeps comes into the client's queue a batch at a time, so
      the rest waits there under MaxQueuedMessages }
    if vPeer.Queue.Count = 0 then
      FBroker.TakeQueued(vPeer.Session, vPeer.Queue, cTakeBatch);
    if vPeer.Queue.Count = 0 then
      Break;
    vDelivery := TRALMQTTBrokerDelivery(vPeer.Queue[0]);
    vName := vDelivery.Message.Topic;
    vType := sttNormal;
    vId := 0;
    for vInt := 0 to FGateway.PredefinedTopics.Count - 1 do
      if StringRAL(FGateway.PredefinedTopics.ValueFromIndex[vInt]) = vName then
      begin
        vType := sttPredefined;
        vId := StrToIntDef(FGateway.PredefinedTopics.Names[vInt], 0);
      end;
    if (vType = sttNormal) and (Length(vName) = 2) then
    begin
      vType := sttShort;
      vId := RALMQTTSNShortId(vName);
    end;
    if (vType = sttNormal) and (vPeer.Version = sv20) and (vPeer.FindTopic(vName) = 0) then
      vType := sttLong; // 2.0: a topic the client has no alias for travels by name
    if vType = sttNormal then
    begin
      vId := vPeer.IdOf(vName, FGateway.MaxTopics, vNew);
      if vId = 0 then
      begin
        // a full table: 1.2 has no other way to name the topic, so the message goes
        vPeer.Queue.Delete(0);
        vDelivery.Free;
        Continue;
      end;
      if vNew then
      begin
        // the client learns the id before the PUBLISH
        vOut := TRALMQTTSNOut.Create;
        vOut.Registering := True;
        vOut.Expect := snkREGACK;
        vOut.MsgId := vPeer.Ids.Next;
        vOut.TopicId := vId;
        vPacket := TRALMQTTSNPacket.Create(snkREGISTER);
        try
          vPacket.TopicId := vId;
          vPacket.MsgId := vOut.MsgId;
          vPacket.TopicName := vName;
          vOut.Packet := FCodecs[vPeer.Version].Encode(vPacket);
        finally
          vPacket.Free;
        end;
        vPeer.Current := vOut;
        vOut.NextAt := RALMQTTNow + FGateway.RetryInterval;
        Send(vPeer, nil);
        Break;
      end;
    end;
    vPeer.Queue.Delete(0);
    vPacket := TRALMQTTSNPacket.Create(snkPUBLISH);
    try
      vPacket.QoS := Ord(vDelivery.QoS);
      vPacket.Retain := vDelivery.Retain;
      vPacket.TopicType := vType;
      vPacket.TopicId := vId;
      vPacket.TopicName := vName;
      vPacket.Data := vDelivery.Message.Payload;
      if vDelivery.QoS = mqQoS0 then
      begin
        Send(vPeer, vPacket);
        vDelivery.Free;
        Continue;
      end;
      vOut := TRALMQTTSNOut.Create;
      vOut.Delivery := vDelivery;
      vOut.MsgId := vPeer.Ids.Next;
      vPacket.MsgId := vOut.MsgId;
      if vDelivery.QoS = mqQoS1 then
        vOut.Expect := snkPUBACK
      else
        vOut.Expect := snkPUBREC;
      vOut.Packet := FCodecs[vPeer.Version].Encode(vPacket);
      vPeer.Current := vOut;
      vOut.NextAt := RALMQTTNow + FGateway.RetryInterval;
      Send(vPeer, nil);
    finally
      vPacket.Free;
    end;
  end;
  // an awake client: when nothing is left, PINGRESP sends it back to sleep
  if (vPeer.State = spsAwake) and (vPeer.Current = nil) and (vPeer.Queue.Count = 0) then
  begin
    vPacket := TRALMQTTSNPacket.Create(snkPINGRESP);
    try
      vPacket.MessagesRemaining := 0;
      Send(vPeer, vPacket);
    finally
      vPacket.Free;
    end;
    vPeer.State := spsAsleep;
    vPeer.LastReceived := RALMQTTNow;
  end;
end;

procedure TRALMQTTSNGatewayThread.Acked(APeer: TObject; APacket: TRALMQTTSNPacket);
var
  vPeer: TRALMQTTSNPeer;
  vOut: TRALMQTTSNOut;
  vRel: TRALMQTTSNPacket;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  vOut := vPeer.Current;
  if (vOut = nil) or (APacket.Kind <> vOut.Expect) or (APacket.MsgId <> vOut.MsgId) then
    Exit;
  if APacket.Kind = snkPUBREC then
  begin
    vRel := TRALMQTTSNPacket.Create(snkPUBREL);
    try
      vRel.MsgId := vOut.MsgId;
      vOut.Packet := FCodecs[vPeer.Version].Encode(vRel);
    finally
      vRel.Free;
    end;
    vOut.Expect := snkPUBCOMP;
    vOut.Retries := 0;
    vOut.NextAt := RALMQTTNow + FGateway.RetryInterval;
    Send(vPeer, nil);
    Exit;
  end;
  vPeer.Ids.Release(vOut.MsgId);
  vPeer.Current := nil;
  vOut.Free;
  Pump(vPeer);
end;

procedure TRALMQTTSNGatewayThread.Lost(APeer: TObject; APublishWill: boolean);
var
  vPeer: TRALMQTTSNPeer;
  vIndex: IntegerRAL;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  {$IFDEF SNTRACE}WriteLn('GW lost ', vPeer.ClientID, ' ', vPeer.Key);{$ENDIF}
  if APublishWill and vPeer.HasWill and (vPeer.Session <> nil) and (vPeer.WillTopic <> '') then
    try
      FBroker.PublishFrom(vPeer.Session, vPeer.WillTopic, vPeer.WillData,
        TRALMQTTQoS(vPeer.WillQoS and 3), vPeer.WillRetain);
    except
      // a will the broker refuses goes nowhere
    end;
  vPeer.HasWill := False;
  // what was taken and not delivered goes back to the session, not lost
  ReturnPending(vPeer);
  if vPeer.Session <> nil then
  begin
    FBroker.DetachSession(vPeer.Session, vPeer.Expiry = 0);
    vPeer.Session := nil;
  end;
  vPeer.State := spsLost;
  FLock.Acquire;
  try
    vIndex := FByClient.IndexOf(string(vPeer.ClientID));
    if (vIndex >= 0) and (FByClient.Objects[vIndex] = vPeer) then
      FByClient.Delete(vIndex);
  finally
    FLock.Release;
  end;
end;

procedure TRALMQTTSNGatewayThread.ReturnPending(APeer: TObject);
var
  vPeer: TRALMQTTSNPeer;
  vInt: IntegerRAL;
begin
  vPeer := TRALMQTTSNPeer(APeer);
  if vPeer.Current <> nil then
  begin
    vPeer.Ids.Release(vPeer.Current.MsgId);
    if (vPeer.Current.Delivery <> nil) and (vPeer.Current.Expect <> snkPUBCOMP) then
    begin
      // a PUBLISH not acknowledged goes first; one past PUBREC was delivered
      vPeer.Queue.Insert(0, vPeer.Current.Delivery);
      vPeer.Current.Delivery := nil;
    end;
    FreeAndNil(vPeer.Current);
  end;
  if vPeer.Session <> nil then
    FBroker.ReturnQueued(vPeer.Session, vPeer.Queue)
  else
  begin
    for vInt := 0 to vPeer.Queue.Count - 1 do
      TObject(vPeer.Queue[vInt]).Free;
    vPeer.Queue.Clear;
  end;
end;

procedure TRALMQTTSNGatewayThread.Timers;
var
  vInt, vIndex: IntegerRAL;
  vPeer: TRALMQTTSNPeer;
  vNow: Int64RAL;
  vAdvertise: TRALMQTTSNPacket;
  vBroadcast: TRALSocketAddress;
begin
  vNow := RALMQTTNow;
  for vInt := FPeers.Count - 1 downto 0 do
  begin
    vPeer := TRALMQTTSNPeer(FPeers.Objects[vInt]);
    if vPeer.DTLS <> nil then
      vPeer.DTLS.Tick;
    // a connection of the same user took the session over (the broker woke us)
    if (vPeer.Session <> nil) and vPeer.Session.TakenOver then
      TakenOver(vPeer);
    case vPeer.State of
      spsActive, spsAwake:
      begin
        // nothing heard for 1.5 keep alives: lost, the will goes
        if (vPeer.KeepAliveMS > 0) and (vNow - vPeer.LastReceived > (vPeer.KeepAliveMS * 3) div 2) then
          Lost(vPeer, True)
        else
        begin
          // new messages, and the resend of the one waiting for its answer
          if (vPeer.Current <> nil) and (vNow >= vPeer.Current.NextAt) then
          begin
            Inc(vPeer.Current.Retries);
            if vPeer.Current.Retries > FGateway.RetryCount then
              Lost(vPeer, True)
            else
            begin
              // a PUBLISH sent again carries DUP
              if (vPeer.Current.Expect in [snkPUBACK, snkPUBREC]) and (Length(vPeer.Current.Packet) > 2) then
                vPeer.Current.Packet[2 + Ord(vPeer.Current.Packet[0] = 1) * 2] :=
                  vPeer.Current.Packet[2 + Ord(vPeer.Current.Packet[0] = 1) * 2] or $80;
              Send(vPeer, nil);
              vPeer.Current.NextAt := vNow + FGateway.RetryInterval;
            end;
          end;
          if vPeer.State in [spsActive, spsAwake] then
            Pump(vPeer);
        end;
      end;
      spsAsleep:
        // a sleeper that never wakes within 1.5 of its sleep is lost
        if (vPeer.SleepMS > 0) and (vNow - vPeer.LastReceived > (vPeer.SleepMS * 3) div 2) then
          Lost(vPeer, True);
      spsNew, spsWillTopic, spsWillMsg, spsAuth:
        if vNow - vPeer.LastReceived > 60000 then
          vPeer.State := spsLost;
    end;
    // a lost record goes after a while (its session is the broker's to keep)
    if (vPeer.State = spsLost) and (vNow - vPeer.LastReceived > 5000) then
    begin
      FLock.Acquire;
      try
        FPeers.Delete(vInt);
        // no record of the clients may point at a freed one
        vIndex := FByClient.IndexOf(string(vPeer.ClientID));
        if (vIndex >= 0) and (FByClient.Objects[vIndex] = vPeer) then
          FByClient.Delete(vIndex);
      finally
        FLock.Release;
      end;
      vPeer.Free;
    end;
  end;
  if (FGateway.AdvertiseInterval > 0) and (FPlain <> nil) and (vNow >= FNextAdvertise) then
  begin
    FNextAdvertise := vNow + Int64RAL(FGateway.AdvertiseInterval) * 1000;
    vAdvertise := TRALMQTTSNPacket.Create(snkADVERTISE);
    try
      vAdvertise.GwId := FGateway.GatewayId;
      vAdvertise.Duration := FGateway.AdvertiseInterval;
      if RALResolve('255.255.255.255', FGateway.Port, mifIPv4, vBroadcast) then
        SendTo(FPlain, vBroadcast, vAdvertise, sv12);
    finally
      vAdvertise.Free;
    end;
  end;
end;

end.
