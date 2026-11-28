# MQTT in PascalRAL

`RALModuleMQTTPackage` is a complete MQTT stack in Object Pascal: client and broker for
MQTT 3.1.1 and 5.0, MQTT-SN 1.2 and 2.0 (draft) client and gateway, and a bridge to the
REST server. It needs no third-party library except OpenSSL for TLS, loaded at run time.
This file is the map for whoever changes it; the user guide is the wiki (`mqtt*.md`
pages), and every normative statement of the standards is traced in
`.agents/MQTT_CONFORMANCE.md`.

## Packages

| package | holds | requires |
|---|---|---|
| `RALModuleMQTTPackage` (runtime) | every unit of this folder | `PascalRAL`, `RALPluginAuthPackage` |
| `RALModuleMQTTDsgn` (design) | `design/RALModuleMQTTReg`: palette, "Test connection", "Test ports", the publication list of `TRALMQTTPublish` | `RALModuleMQTTPackage`, `designide` |
| `RALModuleMQTTDBPackage` (run+design, optional) | `db/RALMQTTDataSetLink`: messages into any `TDataSet` | `RALModuleMQTTPackage`, `RALDBPackage` |

`RALPluginAuthPackage` is required because `TRALMQTTNetTokenAuth` takes its token from
a `TRALClientJWTAuth` or `TRALClientOAuth2`.

## Layers

| layer | units |
|---|---|
| codec | `RALMQTTTypes` (reason codes, properties, reader/writer, UTF-8 rules, monotonic clock), `RALMQTTPacket` (the 15 packets and AUTH, `TRALMQTTFrameReader`), `RALMQTTTopic` (names, filters, matching, `$share`, the broker's topic tree) |
| transport | `RALNetPackage` (`src/net`): `RALSocket` (one socket code for every OS: ws2_32 or libc declarations, `poll`/`WSAPoll`, Happy Eyeballs), `RALTLS` (OpenSSL TLS and DTLS, client and server; the client resumes its session through `RALTLSSessions` when `SSL.ResumeSession`, the default), `RALWebSocket` (RFC 6455, both sides; MQTT sets `Protocol := 'mqtt'`), `RALSocketProxy` (HTTP CONNECT, SOCKS5) |
| session | `RALMQTTSession` (packet ids, topic aliases, broker URIs), `RALMQTTStore` (client session file with a CRC per record), `RALMQTTBrokerStore` (broker journal) |
| authentication | `RALMQTTAuth`: SCRAM-SHA-1/256/512 both sides (over `RALSCRAM` of `src/crypto`, whose `ERALSCRAMError` becomes the MQTT reason code), PBKDF2, and the client authenticators |
| client | `RALMQTTClient` (`TRALMQTTCustomClient`, `TRALMQTTClient`), `RALMQTTActions` |
| MQTT-SN | `RALMQTTSNTypes` (one packet object, the codec interface), `RALMQTTSNPacket12`, `RALMQTTSNPacket20`, `RALMQTTSNClient`, `RALMQTTSNGateway` |
| broker | `RALMQTTBroker` (`TRALMQTTBroker`, a `TRALServer`), `RALMQTTRestModule` |

## The client

- `BrokerURL` takes `mqtt://`, `mqtts://`, `ws://`, `wss://` (also `tcp`, `ssl`, `tls`);
  `BrokerURLs` lists alternatives tried in turn. `ProtocolVersion` is 5.0 by default and
  `VersionFallback` retries with 3.1.1 when the broker refuses 5.0, closes or stays
  silent before the CONNACK.
- One thread per client runs the connection. Events run on the main thread
  (`SynchronizeEvents`), except in a console program, which has no loop to run them.
  While `MaxPendingMessages` (10000) wait for the main thread a new QoS 0 message is
  dropped (`DroppedMessages`) and a QoS 1/2 acknowledgement waits for its handler.
  `AckMode`: `amAfterHandler` (default) acknowledges after `OnMessage` returns, so a
  program that dies in the handler gets the message again.
- `Subscriptions` (with `OnMessage`, `Messages`, `MessagesControl` per item) and
  `Publications` (published by name or by `TRALMQTTPublish`) are collections for the
  Object Inspector. A component derived from `TRALMQTTMessageListener` hears every
  message through `AddListener` (that is how `TRALMQTTDataSetLink` works).
- QoS 1 and 2 are stored before they are sent: `SessionStore` `mskFile` (default, in
  `SessionFolder`, `SyncWrites`) or `mskMemory`. Messages published while offline wait
  in the queue (`OfflineQueueSize`).
- `TestConnection` connects a copy of the connection settings and reports; the IDE's
  "Test connection" calls it. The component itself is never connected by the IDE.

### Certificates

`SSL.Pins`, `SSL.Verify` and `OnValidateServerCert` follow the rule of `TRALClient`
(`src/engine/SSL.md`): the event decides, else a pin, else OpenSSL's verdict (chain and
host name). `RALMQTTAcceptCertificate` is that rule. A client certificate is
`SSL.CertFile`/`SSL.KeyFile`.

### Authentication

| component | for |
|---|---|
| `TRALMQTTBasicAuth` | user name and password in the CONNECT |
| `TRALMQTTSCRAMAuth` | SCRAM-SHA-1/256/512 (5.0 enhanced authentication) |
| `TRALMQTTNetTokenAuth` | a token from a JWT or OAuth2 authenticator of the REST client |
| `TRALMQTTSelfTokenAuth` | a JWT the client signs itself (cloud brokers that want one) |
| `TRALMQTTSASAuth` | shared access signatures (Azure IoT Hub, Event Grid) |
| `TRALMQTTCustomAuth` | any other AUTH method, by events |

## The broker

`TRALMQTTBroker` descends from `TRALServer`. Each CONNECT goes through
`ValidateRequest` and `ProcessCommands` on an internal route `mqtt/connect`, so the
server's security plugins (lists, flood, brute force) and authenticators judge MQTT
logins as they judge HTTP requests. A password judged against `Users` and a SCRAM proof
are reported to the `ppAuthResult` plugins (`ReportAttempt`), so brute force counts them
as it counts an authenticator's. The HTTP properties that mean nothing to a broker
are hidden in the IDE (`IsPropertyRelevant`).

- Ports: `Port` (TCP), `TLSPort` (needs `SSL.Enabled` and a certificate),
  `WebSocketPort` (`WebSocketTLS` for wss, `WebSocketPath`).
- Before its CONNECT is accepted a connection is judged by its address when accepted
  (`ValidateAddress`: lists, brute force, flood - so a flood or rate limit counts a
  connection twice, at the accept and at the CONNECT), reads at most `MaxConnectSize`
  (256 KB) per packet, has `ConnectTimeout` (30 s) and counts among the
  `MaxPendingPerAddress` (256) of its address (IPv6 by /64); past these it closes.
- Users: an authenticator linked to the server, else `Users` (`name=password`, also the
  SCRAM users; names are case-sensitive), else `OnConnect`. `AllowAnonymous` is False by
  default, as in Mosquitto 2.
- The user is what the authentication proved (`TRALMQTTBrokerClient.User`): the
  authenticator's `Identity.Name` (a token's subject), the `Users` entry, the SCRAM user;
  `OnConnect`/`OnAuthChallenge` set it when they authenticate. The declared user name
  never counts on its own: one that differs from the proved user is refused (0x86), and
  an anonymous client is the user `''`. A client identifier belongs to the user whose
  session holds it: another user cannot resume, take over or clean it (0x85). The journal
  keeps the user of each session; one restored from a journal written before that has no
  user: the first user that resumes it owns it, and what was queued for it and that user
  may not read is dropped.
- An application that authenticates in `OnConnect` (no authenticator, no `Users` entry
  for the client, AllowAnonymous on): a client the handler accepts and leaves without a
  `User` gets the user name it declared as its user, so per-user rules, `%u`, the
  ownership of its client identifier and `MaxSessionsPerUser` hold for it.
- `Permissions`: rules of user, client id, topic filter (`%u`, `%c` stand for the user
  and the client as one literal level: a rule with them does not apply when the value
  is empty or holds `+`, `#` or `/`), access and allow; the first that matches decides.
  With no rule everything is allowed; with rules, what no rule matches is refused.
- Takeover: the connection taken over gets 0x8E and nothing more it sends is served;
  handlers read `FSession` under `FLock` (a takeover with Clean Start frees it). Its will
  goes as for a connection lost: one with a Will Delay waits, so the connection that
  resumes the session drops it, and a Clean Start that ends the session publishes it. An
  MQTT-SN session the gateway holds (`FAttached`) and that a TCP client (or a client of a
  second gateway) takes over leaves the tables (`FTakenOver`), still counts in
  `MaxSessions` and is freed by the gateway's `DetachSession`; one whose client is away is
  freed at once. A TCP session an MQTT-SN client resumes hands it what was in flight.
- Retained messages, will with delay, shared subscriptions, session expiry, topic
  aliases, Receive Maximum, `$SYS` topics (`SysTopics`), takeover of a client id.
- The journal (`SessionStore = mskFile`, in `DataFolder`, a `RALMQB02` file; `01` is
  read and written again) keeps sessions with their user, subscriptions, the QoS 2
  identifiers received and not released, queued messages and retained messages across a
  restart. Under the broker's lock the records are only sealed in memory (`Flush`, a
  ticket); outside it, before the acknowledgement that depends on them, `Sync` writes
  everything sealed in one write and one fsync that serve every connection waiting (group
  commit; QoS 0 and the rest reach the file within the timer's second). The file is never
  touched under the lock: on NTFS a write waits for an fsync of the same file. A message
  for many sessions is written once (`DataPut`, per routing pass) and each session refers
  to it. No copy of the state stays in memory: a compaction starts when the file is four
  times what the last one left, replays the file on a thread of its own into
  `<file>.new`, and a later `Sync` copies the bytes written meanwhile and swaps the files
  in one step (`RALMQTTReplaceFile`); a failure anywhere leaves a whole journal, and a
  write always starts at the end of the last whole record.
- Limits, all on by default and 0 for none: `MaxOutboxSize` (16 MB a connection keeps
  encoded for a client that does not read: the broker's own messages take half of it -
  past that QoS 0 is dropped and QoS 1/2 wait in the queue - and the other half is the
  room of the answers, so a client whose answers outgrow it gets 0x97 and is closed),
  `MaxQueuedMessages` (1000), `MaxSessions` (100 000), `MaxSessionsPerUser` (10 000),
  `MaxSubscriptions` (10 000 per session), `MaxRetainedMessages` (100 000),
  `MaxRetainedSize` (1 GB), `MaxTopicLevels` (256) and `MaxSessionExpiry` (7 days, which
  also ends the sessions of 3.1.1 and MQTT-SN 1.2, and those a journal kept with a longer
  one). Refusals are Quota exceeded (0x97); claiming a session of an old journal counts
  in `MaxSessionsPerUser` as a new one.
- Client identifiers, user names and topics are compared by their bytes
  (`TRALMQTTStringList`), never by the locale: two spellings of one accented letter are
  two identifiers.
- Routing costs what it delivers: the topic tree (subscriptions, and retained messages
  by topic) is walked with an explicit stack and finds a level by hash; a message's
  topic is split once for the permissions of all its subscribers; overlapping
  subscriptions of one session merge through a mark on the session; what a session has
  in flight is indexed by packet identifier.
- Each connection has a send window that grows like TCP slow start; after connections
  that ended soon it starts small. That is what keeps a client on a link that keeps
  dropping from live-locking on redeliveries.
- `TestPorts` says whether the ports are free and the certificate loads; the IDE's
  "Test ports" calls it.

### Upgrading a broker from 1.x

What existing applications must change, since the user became what the authentication
proved:

- An unauthenticated client is the user `''`: rules written for the user name it
  declares no longer match, `%u` rules do not apply, and every such client shares one
  `MaxSessionsPerUser` and the ownership of the client identifiers. Authenticate with an
  authenticator or `Users`, or in `OnConnect` (a client the handler accepts and leaves
  without `User` has its declared name as its user).
- MQTT-SN 1.2 clients carry no credentials: with `AllowAnonymous` False (the default)
  they are refused; set `AllowAnonymous`, or serve them 2.0 with PLAIN or SCRAM. QoS -1
  publications are dropped unless `QoSMinusOneUser` names a user the `Permissions`
  allow, or the broker takes anonymous clients.
- The REST bridge without an HTTP authenticator publishes and reads as an anonymous
  client: refused (403) unless the broker takes anonymous clients.
- `Users` names are case-sensitive: `Alice=x` no longer logs in `alice`.
- An extension's `AttachSession` takes the user it proved (`AUser`, `''` for anonymous)
  and has an overload with the reason of a refusal (`AReasonCode`); a session it
  attaches is held until `DetachSession`.

### Extensions

`TRALMQTTBrokerExtension` is how something that is not a TCP connection becomes a
client of the broker: `AttachSession`, `SubscribeSession`, `PublishFrom`,
`TakeQueued`/`ReturnQueued`, `DetachSession`, `SetExternal` (a wake callback, called
under the broker's lock: only signal there). The MQTT-SN gateway is the extension in
this package.

## MQTT-SN

- The client (`TRALMQTTSNClient`, version in `SNVersion`) keeps one request in flight,
  as the standard asks, resent every `RetryInterval` up to `RetryCount`; past that the
  gateway is taken as lost. QoS -1 (`PublishMinusOne`) needs no connection. `Sleep_`
  and `Wake` are the sleeping-client procedure. `DTLS` uses the same TLS options.
- The gateway (`TRALMQTTSNGateway`, linked by `Broker`) is aggregating: each MQTT-SN
  client is a session of the broker itself. One thread, plain UDP on `Port`, DTLS on
  `DTLSPort` with the broker's certificate, 1.2 and 2.0 side by side
  (`Versions`). A client that is not known yet is told apart by its CONNECT: a 1.2
  CONNECT has protocol id 1 where 2.0 has its correlation id, so the whole 1.2 reading
  is checked (`RALMQTTSNConnectIs12`). A client the gateway gave up on gets a
  DISCONNECT when it talks again, so it knows to reconnect.
- A CONNECT is judged as the broker judges its own (`LoginClient`: the server's plugins
  and authenticators, `Users`, `AllowAnonymous`, `OnConnect` with `Listener` `udp` or
  `dtls`), and the session belongs to the user proved. 1.2 carries no credentials, so
  its clients are anonymous; 2.0 authenticates by `PLAIN` (RFC 4616: a user name and
  password, or a token, from the client's `Authentication`) or by a SCRAM method of
  `AuthMethods`. The identifier on a client of another address is taken over only by
  its user; a client whose session was taken over (also by a TCP client) gets a
  DISCONNECT (2.0: 0x8E). A new CONNECT on an address ends what its former connection
  held, and a refused CONNECT keeps no record past the gateway's next pass (forged
  sources do not fill `MaxClients`).
- Plain UDP (`Port`) proves no source: a PLAIN password refused there is not reported to
  brute force (a forged datagram would block the address it names), so brute force does
  not protect PLAIN on the plain port. Serve password logins on `DTLSPort` (its cookie
  proves the source, and brute force counts there) or by SCRAM (counted by
  `ReportLogin`), and set `Port` to 0 where only DTLS should be served.
- A client takes what its broker session keeps 32 messages at a time, as it can send
  them: the rest waits in the session under `MaxQueuedMessages`, as for a TCP client.
- QoS -1 (`AllowQoSMinusOne`) has no connection and a source anyone can forge: only the
  address lists judge it (`ValidateListedAddress`: flood and rate limit would count a
  forged source against the address it names), then the permissions judge
  `QoSMinusOneUser` (empty: anonymous, taken only where the broker takes anonymous
  clients); never `$` topics.
- 1.2 learns topic ids through REGISTER (both ways); 2.0 sends the topic name until the
  client has an alias for it. In 2.0 the SUBACK reason code is the granted QoS. A client
  gets at most `MaxTopics` ids per session (1000), never reused: past it a REGISTER (and
  a 1.2 SUBSCRIBE to a name) is refused with congestion, 2.0 gets names, and a message a
  1.2 client could only get by a new id is dropped.
- Not implemented: the 2.0 PROTECTION envelope.

## The REST bridge

`TRALMQTTRestModule` is a module of any RAL HTTP server, linked to a broker:
`POST <Domain>/publish/<topic>` (`qos`, `retain` from the query or `X-MQTT-QoS`,
`X-MQTT-Retain`), `GET <Domain>/retained/<topic>`, `GET <Domain>/clients`,
`GET <Domain>/stats`. The server's plugins and authentication apply; the topic goes
through the broker's `Permissions` with the HTTP user, the identity an authenticator
accepted (Basic name or token subject), never an unchecked header. Without one the HTTP
client is an anonymous MQTT client: taken only where the broker takes those
(`AllowAnonymous`, no authenticator on the broker), else 403 (`AllowedWithoutSession`). A
`$` topic is refused (403), as for MQTT clients; a topic past `MaxTopicLevels` is 400 and
a retained message past `MaxRetainedMessages`/`MaxRetainedSize` 507 Insufficient Storage. A retained message keeps its publisher's
Content Type only when it is JSON, plain text, octet-stream, PNG or JPEG (anyone who may
publish there picks it, and it is served from the HTTP server's origin); the rest goes as
`application/octet-stream`, the original in `X-MQTT-Content-Type`, always with `nosniff`.

## Traps

- **Wire text on Delphi.** `string` is UTF-16 on Delphi and 8-bit on FPC. Text that
  goes on the wire (HTTP of the WebSocket handshake, proxy requests) must be built in
  `AnsiString`/`StringRAL`; a `Move(Pointer(S)^, ..., Length(S))` of a `string` sends
  half of a UTF-16 text on Delphi and works on FPC.
- **Poll constants differ on Windows** (`POLLIN` is `POLLRDNORM or POLLRDBAND`):
  `RALMQTTPoll` maps them; never pass the POSIX numbers to `WSAPoll`.
- **SIGPIPE** kills a POSIX process that writes to a closed TLS socket: it is ignored
  when the TLS unit loads, unless the application installed a handler.
- **Mosquitto 2.0 resends its whole in-flight set at each reconnect**, beyond the
  Receive Maximum the new CONNECT announces. On a link that is cut after a few hundred
  bytes the acknowledgements never get back; a subscriber there keeps
  `ReceiveMaximum` small from the first connection.
- **The broker's wake callback runs under its lock**: an extension only signals there
  and takes the messages from its own thread (`TakeQueued`).

## Tests

The orchestrator suite `mqtt`/`mqttfpc` (`RALOrquestrador/suite/mqtt`) runs against the
broker of RAL itself: exchange in both versions, WebSocket, TLS with a pin, a link that
cuts connections, MQTT-SN 1.2 and 2.0 with datagram loss, and the REST bridge.
Interoperability with Mosquitto, Paho (Python) and an independent MQTT-SN 1.2 encoder
was checked during development; see the plan's state for what each covered.
